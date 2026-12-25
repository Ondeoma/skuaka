package skuaka.api

import sbirds.shared.SafePath
import sbirds.devidp.FakeIdp
import sbirds.http.{RateLimitConfig, SecurityHeaders}
import sbirds.net.NetGuard
import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.headers.{Cookie, Location}
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import sbirds.auth.{OidcClient, OidcConfig, SecretBox}
import skuaka.core.ErrorCode
import skuaka.db.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.devidp.DevIdp
import skuaka.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * OIDC のログインから予定の操作までを、開発用の IdP（DevIdp）と本物の DB（skuaka_test）で通しで確かめる.
 * DB は docker-compose.dev.yml（:54349）. TEST_DATABASE_URL で変えられる.
 */
class FlowSpec extends munit.CatsEffectSuite {

  private val dbCfg = DbConfig(
    sys.env.getOrElse("TEST_DATABASE_URL", "jdbc:postgresql://localhost:54349/skuaka_test"),
    "skuaka",
    "skuaka",
    4
  )
  private val issuer = "http://localhost:9999"
  private val kakapoCb = "http://localhost:5199/api/connections/callback"
  private val apiCfg = ApiConfig(
    cookieSecure = false,
    publicUrl = "http://localhost:8095",
    oauthClients = List(
      OAuthClient(
        "skakapo",
        "skakapo-test-secret-0123456789",
        kakapoCb,
        "skakapo",
        List(TokenScope.Read, TokenScope.Write)
      ),
      OAuthClient("reader", "reader-test-secret-0123456789", "http://localhost:5200/cb", "reader")
    ),
    adminGroups = Set("skuaka-admins")
  )

  // ---------------------------------------------------------------- 偽の skaka（Web 会議）

  private val skakaUrl = "http://skaka.test"

  /** 偽の skaka が受けた要求（"POST /api/rooms {...}" など）と、発行したトークンが有効か. */
  private val skakaCalls = new java.util.concurrent.ConcurrentLinkedQueue[String]()
  private val skakaValid = new java.util.concurrent.atomic.AtomicBoolean(true)
  private val roomSeq = new java.util.concurrent.atomic.AtomicInteger(0)

  private val fakeSkaka: HttpRoutes[IO] = {
    import org.http4s.dsl.io.*
    val basicOk = (r: Request[IO]) =>
      r.headers.get[org.http4s.headers.Authorization].exists(_.credentials ==
        org.http4s.headers.Authorization(BasicCredentials("skuaka", "skuaka-test-secret-0123456789")).credentials)
    val bearerOk = (r: Request[IO]) =>
      skakaValid.get && r.headers.get[org.http4s.headers.Authorization].exists(_.credentials ==
        Credentials.Token(AuthScheme.Bearer, "skaka_test"))
    HttpRoutes.of[IO] {
      case r @ POST -> Root / "oauth" / "token" if basicOk(r) =>
        r.as[UrlForm].flatMap { f =>
          skakaCalls.add(s"token ${f.getFirst("code").getOrElse("")} ${f.getFirst("redirect_uri").getOrElse("")}")
          if f.getFirst("code").contains("good-code") && f.getFirst("code_verifier").exists(_.length >= 43) then {
            skakaValid.set(true); Ok(Json.obj("access_token" -> "skaka_test".asJson, "token_type" -> "Bearer".asJson))
          } else BadRequest()
        }
      case r @ POST -> Root / "oauth" / "revoke" if basicOk(r) =>
        r.as[UrlForm].flatMap(f => IO(skakaCalls.add(s"revoke ${f.getFirst("token").getOrElse("")}")) *> Ok())
      case r @ POST -> Root / "api" / "rooms" =>
        if !bearerOk(r) then IO.pure(Response[IO](Status.Unauthorized))
        else
          r.as[Json].flatMap { j =>
            val code = s"room-${roomSeq.incrementAndGet()}"
            skakaCalls.add(s"POST /api/rooms ${j.noSpaces}")
            Created(Json.obj("code" -> code.asJson, "url" -> s"$skakaUrl/r/$code".asJson))
          }
      case r @ PUT -> Root / "api" / "rooms" / code / "event" =>
        if !bearerOk(r) then IO.pure(Response[IO](Status.Unauthorized))
        else r.as[Json].flatMap(j => IO(skakaCalls.add(s"PUT /api/rooms/$code/event ${j.noSpaces}")) *> Ok(Json.obj()))
    }
  }

  // ---------------------------------------------------------------- 偽の stui（チャット）と、Webhook の受け手

  private val stuiUrl = "http://stui.test"

  /** 偽の stui・Webhook の受け手が受けた要求（"notify {...}"・"hook /hooks/abc {...}"・"recv {ヘッダー} {...}" など）と、トークンが有効か. */
  private val stuiCalls = new java.util.concurrent.ConcurrentLinkedQueue[String]()
  private val stuiValid = new java.util.concurrent.atomic.AtomicBoolean(true)

  private val fakeStui: HttpRoutes[IO] = {
    import org.http4s.dsl.io.*
    val basicOk = (r: Request[IO]) =>
      r.headers.get[org.http4s.headers.Authorization].exists(_.credentials ==
        org.http4s.headers.Authorization(BasicCredentials("skuaka", "stui-test-secret-0123456789")).credentials)
    val bearerOk = (r: Request[IO]) =>
      stuiValid.get && r.headers.get[org.http4s.headers.Authorization].exists(_.credentials ==
        Credentials.Token(AuthScheme.Bearer, "stui_test"))
    HttpRoutes.of[IO] {
      case r @ POST -> Root / "oauth" / "token" if basicOk(r) =>
        r.as[UrlForm].flatMap(f =>
          if f.getFirst("code").contains("good-code") then {
            stuiValid.set(true); Ok(Json.obj("access_token" -> "stui_test".asJson, "token_type" -> "Bearer".asJson))
          } else BadRequest()
        )
      case r @ POST -> Root / "oauth" / "revoke" if basicOk(r) => IO(stuiCalls.add("revoke")) *> Ok()
      case r @ GET -> Root / "api" / "channels" =>
        if !bearerOk(r) then IO.pure(Response[IO](Status.Unauthorized))
        else
          Ok(Json.arr(
            Json.obj(
              "id" -> "c1".asJson,
              "name" -> "general".asJson,
              "kind" -> "public".asJson,
              "member" -> true.asJson
            ),
            Json.obj("id" -> "c2".asJson, "name" -> "old".asJson, "kind" -> "public".asJson, "archived" -> true.asJson),
            Json.obj("id" -> "d1".asJson, "name" -> "dm".asJson, "kind" -> "dm".asJson)
          ))
      case r @ POST -> Root / "api" / "apps" / "notify" =>
        if !bearerOk(r) then IO.pure(Response[IO](Status.Unauthorized))
        else r.as[Json].flatMap(j => IO(stuiCalls.add(s"notify ${j.noSpaces}")) *> Created(Json.obj()))
      case r @ POST -> Root / "hooks" / token =>
        r.as[Json].flatMap(j => IO(stuiCalls.add(s"hook $token ${j.noSpaces}")) *> Ok())
    }
  }

  private val fakeRecv: HttpRoutes[IO] = {
    import org.http4s.dsl.io.*
    HttpRoutes.of[IO] { case r @ POST -> Root / "recv" =>
      r.bodyText.compile.string.flatMap { body =>
        val h = (k: String) => r.headers.get(CIString(k)).fold("")(_.head.value)
        IO(stuiCalls.add(s"recv ${h("X-Skuaka-Event")} ${h("X-Skuaka-Signature")} $body")) *> Ok()
      }
    }
  }

  /** 通知先の送り先（ホストで分ける）. */
  private val hookHttp: Client[IO] = Client.fromHttpApp(HttpApp[IO](req =>
    (if req.uri.host.exists(_.value == "hooks.test") then fakeRecv else fakeStui).orNotFound.run(req)
  ))

  @volatile private var hookService: HookService = null

  // ---------------------------------------------------------------- 偽の iCalendar の配信（購読のテスト）

  private val icsBody = new java.util.concurrent.atomic.AtomicReference[String]("")
  private val fakeIcs: HttpRoutes[IO] = {
    import org.http4s.dsl.io.*
    HttpRoutes.of[IO] {
      case GET -> Root / "cal.ics" =>
        IO.pure(sbirds.http.HttpParts.text(Status.Ok, icsBody.get, MediaType.unsafeParse("text/calendar")))
      case GET -> Root / "moved.ics" =>
        IO.pure(Response[IO](Status.Found).putHeaders(Location(uri"http://ics.test/cal.ics")))
    }
  }

  // 秘密の値の暗号化（APP_SECRET の鍵）
  private val appSecret = "test-app-secret-0123456789-abcdef"
  private val box = skuaka.auth.SecretBox(appSecret)
  private val secrets = new Secrets(box)

  /** IdP とアプリ（ルート）を用意する. DB はまっさらにする. */
  private val fixture = ResourceSuiteLocalFixture(
    "app",
    for {
      _ <- Resource.eval(IO.blocking {
        val c = java.sql.DriverManager.getConnection(dbCfg.url, dbCfg.user, dbCfg.password)
        try c.createStatement().execute("drop schema public cascade; create schema public")
        finally c.close()
      })
      _ <- Resource.eval(Database.migrate(dbCfg))
      xa <- Database.transactor(dbCfg)
      idp <- Resource.eval(DevIdp.create(issuer, "skuaka", "skuaka-test-secret-0123456789"))
      oidc <- Resource.eval(OidcClient.create(
        OidcConfig(issuer, "skuaka", "skuaka-test-secret-0123456789", "http://localhost:8095/auth/callback"),
        Client.fromHttpApp(idp.routes.orNotFound)
      ))
    } yield {
      val users = new UserStore(xa); val cals = new CalendarStore(xa, users, secrets); val events = new EventStore(xa)
      val sess = new SessionAuth(users, apiCfg)
      val tokens = new sbirds.links.IntegrationTokenStore(xa)
      val skaka = new SkakaService(new sbirds.links.LinkClient(
        sbirds.links.LinkConfig("skaka", skakaUrl, skakaUrl, "skuaka", "skuaka-test-secret-0123456789", "read write"),
        Client.fromHttpApp(fakeSkaka.orNotFound),
        tokens,
        box
      ))
      val stui = new sbirds.links.StuiClient(new sbirds.links.LinkClient(
        sbirds.links.LinkConfig("stui", stuiUrl, stuiUrl, "skuaka", "stui-test-secret-0123456789", "read write"),
        Client.fromHttpApp(fakeStui.orNotFound),
        tokens,
        box
      ))
      hookService =
        new HookService(
          new HookStore(xa, secrets),
          Some(stui),
          hookHttp,
          NetGuard.Policy.allowAll,
          apiCfg.publicUrl,
          allowHttp = true
        )
      val importer =
        new CalendarImporter(
          Client.fromHttpApp(fakeIcs.orNotFound),
          cals,
          events,
          users,
          NetGuard.Policy.allowAll,
          manualSyncGap = Duration.Zero
        )
      val app = ApiRoutes(
        Some(oidc),
        users,
        cals,
        events,
        sess,
        apiCfg,
        Some(skaka),
        oauth = Some(new OAuthStore(xa)),
        importer = Some(importer),
        stui = Some(stui),
        hooks = Some(hookService),
        resources = new ResourceStore(xa),
        idp = sbirds.auth.IdpDirectory.none
      ).orNotFound
      (idp.routes.orNotFound, app, xa)
    }
  )

  override def munitFixtures = List(fixture)

  private def location(r: Response[IO]): Uri =
    r.headers.get[Location].map(_.uri).getOrElse(fail(s"no Location (${r.status})"))

  /** IdP でログインして、セッションの Cookie を受け取る. */
  private def login(name: String, email: String, groups: String = ""): IO[String] = {
    val (idp, app, _) = fixture()
    for {
      r1 <- app.run(Request[IO](Method.GET, uri"/auth/login?returnTo=/week"))
      _ = assertEquals(r1.status, Status.Found)
      auth = location(r1)
      _ = assertEquals(auth.path.renderString, "/authorize")
      _ = assertEquals(auth.params.get("code_challenge_method"), Some("S256"))
      form =
        UrlForm(List("client_id", "redirect_uri", "state", "nonce", "code_challenge").map(k => k -> auth.params(k)) ++
          List("name" -> name, "email" -> email, "groups" -> groups)*)
      r2 <- idp.run(Request[IO](Method.POST, uri"/authorize").withEntity(form))
      cb = location(r2)
      _ = assertEquals(cb.path.renderString, "/auth/callback")
      // ログインを始めたブラウザの Cookie がなければ断る（他人のログインを踏ませる攻撃を防ぐ）
      r0 <- app.run(Request[IO](Method.GET, Uri(path = cb.path, query = cb.query)))
      _ = assertEquals(r0.status, Status.BadRequest, "callback without the login cookie")
      back = Request[IO](Method.GET, Uri(path = cb.path, query = cb.query))
      r3 <- app.run(r1.cookies.foldLeft(back)((q, c) => q.addCookie(c.name, c.content)))
      _ = assertEquals(r3.status, Status.Found, "callback")
      _ = assertEquals(location(r3).renderString, "/week")
    } yield r3.cookies.find(_.name == "skuaka_session").map(_.content).getOrElse(fail("no session cookie"))
  }

  private def call(token: String, m: Method, path: String, body: Option[Json] = None): IO[Response[IO]] = {
    val (_, app, _) = fixture()
    val base = Request[IO](
      m,
      Uri.unsafeFromString(path)
    ).putHeaders(Cookie(RequestCookie("skuaka_session", token)), Header.Raw(CIString("X-Skuaka"), "1"))
    app.run(body.fold(base)(base.withEntity(_)))
  }

  private def json[A: io.circe.Decoder](r: Response[IO]): IO[A] =
    if r.status.isSuccess then r.as[A] else r.bodyText.compile.string.flatMap(t => IO(fail(s"${r.status}: $t")))

  /** エラーの応答のコード（{"error": …, "code": …}）. */
  private def errorCode(r: Response[IO]): IO[Option[String]] = r.as[Json].map(_.hcursor.get[String]("code").toOption)

  test("OIDC でログインし、自分のカレンダーができる. 同じ state は2回使えない") {
    for {
      t <- login("山田 太郎", "yamada@example.com")
      me <- call(t, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assertEquals(me.name, "山田 太郎")
      cs <- call(t, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
      _ = assertEquals(cs.map(c => (c.name, c.role, c.primary)), List(("山田 太郎", CalRole.Owner, true)))
      // ログアウトすると、IdP の end_session_endpoint へ（client_id で知らせ、id_token_hint は渡さない）
      out <- call(t, Method.POST, "/auth/logout").flatMap(json[Json])
      url = out.hcursor.get[String]("redirect").getOrElse("")
      _ = assert(url.startsWith(s"$issuer/logout?") && url.contains("client_id=skuaka"), url)
      _ = assert(!url.contains("id_token_hint"), url)
      gone <- call(t, Method.GET, "/api/me")
      _ = assertEquals(gone.status, Status.Unauthorized)
    } yield ()
  }

  test("セッションには ID トークンではなく要る項目だけを持つ. 前の版が持った ID トークンでもアプリの一覧が読める") {
    val (_, _, xa) = fixture()
    val b64 = (s: String) => java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes("UTF-8"))
    for {
      t <- login("項目 確認", "claims@example.com")
      stored <- sql"select sso_claims from session where token_hash = ${sbirds.auth.Crypto.sha256(t)}"
        .query[Option[String]].unique.transact(xa)
      keys = stored.flatMap(io.circe.parser.parse(_).toOption).flatMap(_.asObject).map(_.keys.toSet)
      _ = assertEquals(keys, Some(Set("iss", "aud", "sub")))
      _ = assert(!stored.exists(s => s.contains("email") || s.contains("eyJ")), stored) // メールアドレス・JWT は持たない
      me <- call(t, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assertEquals(me.appNames.get("_sso:aud"), Some("skuaka"))
      // 前の版のセッション（ID トークンそのもの）に置き換えても読める
      payload = Json.obj(
        "iss" -> issuer.asJson,
        "aud" -> "skuaka".asJson,
        "sub" -> "old".asJson,
        "sbirds_apps" -> Json.obj("stui" -> "チャット".asJson)
      )
      jwt = s"${b64("""{"alg":"RS256"}""")}.${b64(payload.noSpaces)}.sig"
      _ <- sql"update session set sso_claims = $jwt where token_hash = ${sbirds.auth.Crypto.sha256(t)}".update.run
        .transact(xa)
      old <- call(t, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assertEquals(old.appNames.get("stui"), Some("チャット"))
      _ = assertEquals(old.appNames.get("_sso:sub"), Some("old"))
    } yield ()
  }

  test("IdP の利用者を先に登録すると共有の候補に出て、ログインしたときに同じ利用者になる") {
    val (_, _, xa) = fixture()
    val users = new UserStore(xa)
    val sub = s"test:${UUID.randomUUID()}"
    val name = s"先に登録${UUID.randomUUID().toString.take(8)}"
    for {
      _ <- users.preRegister(sub, name, Some("pre@example.com"))
      _ <- users.preRegister(sub, "別の名前", None) // すでにあれば何もしない
      found <- users.search(name, 20)
      _ = assertEquals(found.map(_.name), List(name))
      u <- users.upsert(sub, name, Some("pre@example.com"), None)
      _ = assertEquals(u.id, found.head.id)
    } yield ()
  }

  test("アイコンの sruru との連携: 連携中は保存したアイコンでなく IdP のアイコンを出し、やめると元に戻る") {
    val picture = "https://sruru.test/avatars/1"
    val users = new UserStore(fixture()._3)
    def get(id: UUID) = users.find(id).map(_.getOrElse(fail("利用者がいない")))
    (for {
      u <- users.upsert(s"test:${UUID.randomUUID()}", "連携 太郎", None, Some(picture))
      _ <- users.saveAvatar(u.id, "image/png", Array[Byte](1, 2, 3))
      local <- get(u.id)
      _ = assert(local.avatarUrl.exists(_.startsWith(s"/api/users/${u.id}/avatar?v=")), local.avatarUrl)
      _ = assert(local.avatarUploaded && !local.me.avatarSynced)
      _ <- IO(sbirds.db.IdpAvatar.set(true))
      on <- get(u.id)
      _ = assertEquals(on.avatarUrl, Some(picture))
      _ = assert(!on.avatarUploaded && on.me.avatarSynced)
      // sruru に送ったあとは、版を付けた IdP の URL になる（保存したアイコンはそのまま）
      _ <- users.bustIdpAvatar(u.id, java.time.Instant.ofEpochSecond(100))
      busted <- get(u.id)
      _ = assertEquals(busted.avatarUrl, Some(s"$picture?v=100"))
      _ <- IO(sbirds.db.IdpAvatar.set(false))
      off <- get(u.id)
      _ = assertEquals(off.avatarUrl, local.avatarUrl)
      _ = assert(off.avatarUploaded && !off.me.avatarSynced)
    } yield ()).guarantee(IO(sbirds.db.IdpAvatar.set(false)))
  }

  test("callback: IdP の error・error_description の文言は画面に出さない（固定の文言だけ）") {
    val (_, app, _) = fixture()
    app.run(Request[IO](
      Method.GET,
      uri"/auth/callback".withQueryParams(
        Map("error" -> "access_denied_XYZ", "error_description" -> "管理者に 03-0000-0000 へ電話してください", "state" -> "s")
      )
    )).flatMap { r =>
      assertEquals(r.status, Status.Unauthorized)
      r.bodyText.compile.string.map { html =>
        assert(html.contains(skuaka.core.ErrorCode.LoginRejectedByIdp.message), html)
        assert(!html.contains("access_denied_XYZ") && !html.contains("03-0000-0000"), html)
      }
    }
  }

  test("不正な state・X-Skuaka のない更新・未ログインは拒否する") {
    val (_, app, _) = fixture()
    for {
      r1 <- app.run(Request[IO](Method.GET, uri"/auth/callback?code=x&state=unknown"))
      _ = assertEquals(r1.status, Status.BadRequest)
      t <- login("佐藤", "sato@example.com")
      r2 <- app.run(Request[IO](Method.POST, uri"/api/calendars").putHeaders(Cookie(RequestCookie("skuaka_session", t)))
        .withEntity(CalendarReq("x", "#112233", "").asJson))
      _ = assertEquals(r2.status, Status.Forbidden)
      r3 <- app.run(Request[IO](Method.GET, uri"/api/calendars"))
      _ = assertEquals(r3.status, Status.Unauthorized)
    } yield ()
  }

  test("戻り先は同じサイトのパスだけ. 別のサイトへ飛ばす書き方は / にする") {
    val ok = List("/", "/week", "/settings?tab=a&b=1", "/p/AbC-_9", "/day/2026-11-16#x", "/%E4%BA%88")
    ok.foreach(p => assertEquals(SafePath.of(Some(p)), p))
    val ng = List(
      "//evil.example",
      "/\\evil.example",
      "/\t/evil.example",
      "/\n/evil.example",
      "https://evil.example",
      "evil",
      "",
      " //x",
      "/a b",
      "/<script>",
      "/\"x"
    )
    ng.foreach(p => assertEquals(SafePath.of(Some(p)), "/", p))
    assertEquals(SafePath.of(None, "/settings"), "/settings")
    val (_, app, _) = fixture()
    // ログインの戻り先も同じ確認をする（不正なら / に戻る）
    app.run(Request[IO](Method.GET, Uri.unsafeFromString("/auth/login?returnTo=%2F%09%2Fevil.example"))).map(r =>
      assertEquals(r.status, Status.Found)
    )
  }

  test("応答にセキュリティのヘッダーが付く. 大きすぎる本文は 413 で断る") {
    for {
      t <- login("堀 十一", "hori@sec.example.com")
      r1 <- call(t, Method.GET, "/api/me")
      h = (k: String) => r1.headers.get(CIString(k)).map(_.head.value)
      _ = assertEquals(
        (h("X-Content-Type-Options"), h("X-Frame-Options"), h("Content-Security-Policy")),
        (Some("nosniff"), Some("DENY"), Some(SecurityHeaders.StrictCsp))
      )
      _ = assertEquals(h("Strict-Transport-Security"), None) // http で公開しているときは付けない
      r2 <-
        call(t, Method.POST, "/api/calendars", Some(Json.obj("name" -> ("x" * (ApiRoutes.MaxBody.toInt + 10)).asJson)))
      _ = assertEquals(r2.status, Status.PayloadTooLarge)
    } yield ()
  }

  test("IP ごとの回数の制限: ログイン・公開リンクだけ. 信じるプロキシからだけ X-Forwarded-For を使う. IPv6 は /64 でまとめる") {
    import com.comcast.ip4s.*
    def from(ip: String, path: String, xff: Option[String] = None): Request[IO] = {
      val conn = Request.Connection(
        SocketAddress(ip"127.0.0.1", port"8080"),
        SocketAddress(IpAddress.fromString(ip).get, port"50000"),
        false
      )
      val r = Request[IO](Method.GET, Uri.unsafeFromString(path)).withAttribute(Request.Keys.ConnectionInfo, conn)
      xff.fold(r)(v => r.putHeaders(Header.Raw(CIString("X-Forwarded-For"), v)))
    }
    val trusted = List("10.0.0.0/8", "192.0.2.7").flatMap(sbirds.http.RateLimit.proxy)
    assertEquals(
      sbirds.http.RateLimit.clientKey(from("10.1.2.3", "/", Some("6.6.6.6, 203.0.113.9")), trusted),
      Some("203.0.113.9")
    )
    assertEquals(
      sbirds.http.RateLimit.clientKey(from("10.1.2.3", "/", Some("203.0.113.9, 192.0.2.7")), trusted),
      Some("203.0.113.9")
    )
    assertEquals(
      sbirds.http.RateLimit.clientKey(from("198.51.100.1", "/", Some("6.6.6.6")), trusted),
      Some("198.51.100.1")
    ) // 直接来た人は偽れない
    assertEquals(sbirds.http.RateLimit.clientKey(from("2001:db8:1:2:3:4:5:6", "/"), trusted), Some("2001:db8:1:2::/64"))
    assertEquals(sbirds.http.RateLimit.clientKey(Request[IO](), trusted), None)
    var now = scala.concurrent.duration.FiniteDuration(10, "minutes")
    val ok = HttpRoutes.of[IO] { case _ => IO.pure(Response[IO](Status.Ok)) }
    val app = RateLimit(ok, RateLimitConfig(authPerMinute = 3, publicPerMinute = 1, trusted), IO(now)).orNotFound
    for {
      a <- (1 to 4).toList.traverse(_ => app.run(from("203.0.113.5", "/auth/login")))
      _ = assertEquals(a.map(_.status.code), List(200, 200, 200, 429))
      _ = assertEquals(a.last.headers.get(CIString("Retry-After")).map(_.head.value), Some("60"))
      b <- app.run(from("203.0.113.6", "/auth/login")) // 別の人は使える
      c <- app.run(from("203.0.113.5", "/api/me")) // ログインした後の API は数えない
      d <- (1 to 2).toList.traverse(_ => app.run(from("203.0.113.5", "/ics/x.ics")))
      _ = assertEquals((b.status.code, c.status.code, d.map(_.status.code)), (200, 200, List(200, 429)))
      _ = now = now + scala.concurrent.duration.FiniteDuration(1, "minute") // 次の1分になれば、また使える
      e <- app.run(from("203.0.113.5", "/auth/login"))
      _ = assertEquals(e.status.code, 200)
    } yield ()
  }

  test("繰り返しの予定: 展開・この予定だけ変更・これ以降を削除・招待と返事・共有") {
    for {
      a <- login("鈴木", "suzuki@example.com")
      b <- login("田中", "tanaka@example.com")
      bMe <- call(b, Method.GET, "/api/me").flatMap(json[MeDto])
      cal <- call(a, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.head)
      req = EventReq(
        cal.id,
        "定例",
        "",
        "会議室A",
        false,
        "2026-11-02T01:00:00Z",
        "2026-11-02T02:00:00Z",
        "Asia/Tokyo",
        None,
        Some(Recurrence(Recurrence.Weekly)),
        List(bMe.id),
        List(10, 1440, 10),
        None
      )
      ev <- call(a, Method.POST, "/api/events", Some(req.asJson)).flatMap(json[EventDto])
      // 通知は複数（重複を除いて近い順）. 6つ以上は断る
      _ = assertEquals(ev.reminders, List(10, 1440))
      many <- call(a, Method.POST, "/api/events", Some(req.copy(reminders = List(0, 5, 10, 30, 60, 1440)).asJson))
      _ = assertEquals(many.status, Status.BadRequest)
      occ <- call(
        a,
        Method.GET,
        "/api/events?from=2026-11-01&to=2026-12-01&tz=Asia/Tokyo"
      ).flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(
        occ.map(_.start),
        List(
          "2026-11-02T01:00:00Z",
          "2026-11-09T01:00:00Z",
          "2026-11-16T01:00:00Z",
          "2026-11-23T01:00:00Z",
          "2026-11-30T01:00:00Z"
        )
      )
      // 3回目だけ1時間遅らせる
      third = occ(2)
      moved <- call(
        a,
        Method.PUT,
        s"/api/events/${ev.id}?scope=this&occurrence=${third.occurrence}",
        Some(req.copy(start = "2026-11-16T02:00:00Z", end = "2026-11-16T03:00:00Z").asJson)
      ).flatMap(json[EventDto])
      _ = assertEquals(moved.recurrence, None)
      // 4回目以降を消す
      _ <- call(a, Method.DELETE, s"/api/events/${ev.id}?scope=following&occurrence=${occ(3).occurrence}")
      occ2 <- call(
        a,
        Method.GET,
        "/api/events?from=2026-11-01&to=2026-12-01&tz=Asia/Tokyo"
      ).flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(occ2.map(_.start), List("2026-11-02T01:00:00Z", "2026-11-09T01:00:00Z", "2026-11-16T02:00:00Z"))
      // 招待された田中さんにも見え、返事ができるが、変更はできない
      occB <- call(
        b,
        Method.GET,
        "/api/events?from=2026-11-01&to=2026-12-01&tz=Asia/Tokyo"
      ).flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(occB.map(o => (o.invited, o.canEdit)).distinct, List((true, false)))
      rs <-
        call(b, Method.POST, s"/api/events/${ev.id}/rsvp", Some(RsvpReq(Rsvp.Accepted).asJson)).flatMap(json[EventDto])
      _ = assertEquals(rs.myResponse, Some(Rsvp.Accepted))
      no <- call(b, Method.PUT, s"/api/events/${ev.id}", Some(req.asJson))
      _ = assertEquals(no.status, Status.Forbidden)
      // 共有すると田中さんも変更できる. 古い version での変更は 409
      _ <- call(
        a,
        Method.POST,
        s"/api/calendars/${cal.id}/members",
        Some(MemberReq("tanaka@example.com", CalRole.Edit).asJson)
      ).flatMap(json[List[MemberDto]])
      cur <- call(b, Method.GET, s"/api/events/${ev.id}").flatMap(json[EventDto])
      ok <- call(
        b,
        Method.PUT,
        s"/api/events/${ev.id}",
        Some(req.copy(
          title = "定例（変更）",
          start = cur.start,
          end = cur.end,
          recurrence = cur.recurrence,
          version = Some(cur.version)
        ).asJson)
      ).flatMap(json[EventDto])
      _ = assertEquals(ok.title, "定例（変更）")
      stale <- call(a, Method.PUT, s"/api/events/${ev.id}", Some(req.copy(version = Some(cur.version)).asJson))
      _ = assertEquals(stale.status, Status.Conflict)
      // iCalendar の配信
      ics <- call(
        a,
        Method.POST,
        s"/api/calendars/${cal.id}/public",
        Some(PublicLinkReq(CalRole.View).asJson)
      ).flatMap(json[CalendarDto])
      path = ics.publicLink.map(_.icsUrl.stripPrefix(apiCfg.publicUrl)).getOrElse(fail("no ics url"))
      text <- call("", Method.GET, path).flatMap(_.bodyText.compile.string)
      _ = assert(
        text.startsWith("BEGIN:VCALENDAR\r\n") && text.contains("SUMMARY:定例（変更）\r\n") &&
          text.contains("RRULE:FREQ=WEEKLY;UNTIL=20261122\r\n"),
        text
      )
    } yield ()
  }

  private def bearer(token: String, m: Method, path: String, body: Option[Json] = None): IO[Response[IO]] = {
    val (_, app, _) = fixture()
    val base = Request[IO](
      m,
      Uri.unsafeFromString(path)
    ).putHeaders(org.http4s.headers.Authorization(Credentials.Token(AuthScheme.Bearer, token)))
    app.run(body.fold(base)(base.withEntity(_)))
  }

  // for 式でタプルを分解するため
  extension [A](io: IO[A]) {
    private def withFilter(p: A => Boolean): IO[A] =
      io.flatMap(a => if p(a) then IO.pure(a) else IO.raiseError(new MatchError(a)))
  }

  /** MCP のツールを呼び、結果の文字列と isError を返す. */
  private def mcp(token: String, tool: String, args: Json): IO[(String, Boolean)] =
    bearer(
      token,
      Method.POST,
      "/mcp",
      Some(Json.obj(
        "jsonrpc" -> "2.0".asJson,
        "id" -> 1.asJson,
        "method" -> "tools/call".asJson,
        "params" -> Json.obj("name" -> tool.asJson, "arguments" -> args)
      ))
    ).flatMap(json[Json]).map { j =>
      val r = j.hcursor.downField("result")
      (
        r.downField("content").downArray.get[String]("text").getOrElse(j.noSpaces),
        r.get[Boolean]("isError").getOrElse(true)
      )
    }

  test("API トークン: Bearer で REST API を呼べる. 参照のみは変更できない. 管理は画面からだけ. 失効したら使えない") {
    for {
      a <- login("鈴木 一郎", "suzuki@example.com")
      rw <- call(
        a,
        Method.POST,
        "/api/tokens",
        Some(ApiTokenReq("スクリプト", TokenScope.Write, Some(30)).asJson)
      ).flatMap(json[ApiTokenCreated])
      ro <- call(
        a,
        Method.POST,
        "/api/tokens",
        Some(ApiTokenReq("参照", TokenScope.Read, None).asJson)
      ).flatMap(json[ApiTokenCreated])
      _ = assert(rw.token.startsWith("skuaka_") && rw.token.startsWith(rw.info.prefix))
      me <- bearer(rw.token, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assertEquals(me.name, "鈴木 一郎")
      cals <- bearer(ro.token, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
      cal = cals.find(_.primary).getOrElse(fail("no primary"))
      req = EventReq(
        cal.id,
        "API から",
        "",
        "",
        false,
        "2026-12-01T01:00:00Z",
        "2026-12-01T02:00:00Z",
        "Asia/Tokyo",
        None,
        None,
        Nil,
        Nil,
        None
      )
      // 書き込みのトークンは X-Skuaka なしで作れる
      made <- bearer(rw.token, Method.POST, "/api/events", Some(req.asJson))
      _ = assertEquals(made.status, Status.Created)
      // 参照のみは 403
      ro1 <- bearer(ro.token, Method.POST, "/api/events", Some(req.asJson))
      _ = assertEquals(ro1.status, Status.Forbidden)
      // トークンでトークンは作れない
      tk <- bearer(rw.token, Method.POST, "/api/tokens", Some(ApiTokenReq("x", TokenScope.Write, None).asJson))
      _ = assertEquals(tk.status, Status.Forbidden)
      list <- call(a, Method.GET, "/api/tokens").flatMap(json[List[ApiTokenDto]])
      _ = assertEquals(list.map(_.name).toSet, Set("スクリプト", "参照"))
      _ = assert(list.find(_.name == "スクリプト").flatMap(_.lastUsedAt).isDefined)
      // 失効・でたらめなトークンは 401（WWW-Authenticate 付き）
      _ <- call(a, Method.DELETE, s"/api/tokens/${rw.info.id}")
      gone <- bearer(rw.token, Method.GET, "/api/me")
      _ = assertEquals(gone.status, Status.Unauthorized)
      _ = assert(gone.headers.get[org.http4s.headers.`WWW-Authenticate`].isDefined)
      bad <- bearer("skuaka_nope", Method.GET, "/api/me")
      _ = assertEquals(bad.status, Status.Unauthorized)
    } yield ()
  }

  test("MCP: 初期化・ツールの一覧・予定の作成と一覧・繰り返しの1回の変更・空き時間・参照のみの制限") {
    for {
      a <- login("山本 三郎", "yamamoto@example.com")
      _ <- login("小林 四郎", "kobayashi@example.com")
      rw <- call(
        a,
        Method.POST,
        "/api/tokens",
        Some(ApiTokenReq("AI アシスタント", TokenScope.Write, None).asJson)
      ).flatMap(json[ApiTokenCreated]).map(_.token)
      ro <- call(
        a,
        Method.POST,
        "/api/tokens",
        Some(ApiTokenReq("AI アシスタント（参照）", TokenScope.Read, None).asJson)
      ).flatMap(json[ApiTokenCreated]).map(_.token)
      none <- fixture()._2.run(Request[IO](Method.POST, uri"/mcp").withEntity(Json.obj()))
      _ = assertEquals(none.status, Status.Unauthorized)
      init <- bearer(
        rw,
        Method.POST,
        "/mcp",
        Some(Json.obj(
          "jsonrpc" -> "2.0".asJson,
          "id" -> 1.asJson,
          "method" -> "initialize".asJson,
          "params" -> Json.obj("protocolVersion" -> "2025-06-18".asJson)
        ))
      ).flatMap(json[Json])
      _ = assertEquals(init.hcursor.downField("result").get[String]("protocolVersion"), Right("2025-06-18"))
      note <- bearer(
        rw,
        Method.POST,
        "/mcp",
        Some(Json.obj("jsonrpc" -> "2.0".asJson, "method" -> "notifications/initialized".asJson))
      )
      _ = assertEquals(note.status, Status.Accepted)
      tl <- bearer(
        ro,
        Method.POST,
        "/mcp",
        Some(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 2.asJson, "method" -> "tools/list".asJson))
      ).flatMap(json[Json])
      names = tl.hcursor.downField(
        "result"
      ).downField("tools").as[List[Json]].getOrElse(Nil).flatMap(_.hcursor.get[String]("name").toOption)
      _ = assert(names.contains("list_events") && !names.contains("create_event"), names)
      // 作成（自分のタイムゾーン Asia/Tokyo の 10:00 = UTC 01:00）. 毎週月曜、3回
      (c1, e1) <- mcp(
        rw,
        "create_event",
        Json.obj(
          "title" -> "週次MTG".asJson,
          "start" -> "2026-11-16T10:00".asJson,
          "end" -> "2026-11-16T11:00".asJson,
          "recurrence" -> "FREQ=WEEKLY;BYDAY=MO;COUNT=3".asJson,
          "attendees" -> List("kobayashi@example.com").asJson,
          "location" -> "会議室A".asJson
        )
      )
      _ = assert(!e1, c1)
      id = c1.linesIterator.collectFirst { case l if l.startsWith("eventId=") => l.stripPrefix("eventId=") }.getOrElse(
        fail(c1)
      )
      (l1, _) <- mcp(rw, "list_events", Json.obj("from" -> "2026-11-16".asJson, "to" -> "2026-12-06".asJson))
      _ = assert(l1.contains("3件") && l1.contains("2026/11/16(月) 10:00–11:00 週次MTG @会議室A") && l1.contains("ゲスト1人"), l1)
      // 2回目だけ 14:00 へ
      (u1, ue) <- mcp(
        rw,
        "update_event",
        Json.obj(
          "eventId" -> id.asJson,
          "scope" -> "this".asJson,
          "occurrence" -> "2026-11-23T01:00:00Z".asJson,
          "start" -> "2026-11-23T14:00".asJson
        )
      )
      _ = assert(!ue, u1)
      (l2, _) <- mcp(rw, "list_events", Json.obj("from" -> "2026-11-23".asJson, "to" -> "2026-11-23".asJson))
      _ = assert(l2.contains("2026/11/23(月) 14:00–15:00 週次MTG"), l2)
      // 空き時間（9:00〜12:00 で 60分. 過ぎた時間は空きにしないので、今日に左右されない先の日で確かめる）
      (c2, e2) <- mcp(
        rw,
        "create_event",
        Json.obj("title" -> "先の予定".asJson, "start" -> "2099-11-16T10:00".asJson, "end" -> "2099-11-16T11:00".asJson)
      )
      _ = assert(!e2, c2)
      (f1, _) <- mcp(
        rw,
        "find_free_time",
        Json.obj(
          "from" -> "2099-11-16".asJson,
          "to" -> "2099-11-16".asJson,
          "durationMinutes" -> 60.asJson,
          "dayStart" -> "09:00".asJson,
          "dayEnd" -> "12:00".asJson,
          "includeWeekends" -> true.asJson
        )
      )
      _ = assert(f1.contains("09:00–10:00") && f1.contains("11:00–12:00"), f1)
      // 参照のみのトークンで変更すると isError
      (r1, re) <- mcp(ro, "delete_event", Json.obj("eventId" -> id.asJson))
      _ = assert(re && r1.contains("参照のみ"), r1)
      (g1, _) <- mcp(ro, "get_event", Json.obj("eventId" -> id.asJson))
      _ = assert(g1.contains("繰り返し: ") && g1.contains("小林 四郎") && g1.contains("通知: 10分前"), g1)
      (x1, xe) <- mcp(rw, "call_api", Json.obj("method" -> "GET".asJson, "path" -> "/api/me".asJson))
      _ = assert(!xe && x1.contains("山本 三郎"), x1)
    } yield ()
  }

  test("チームへの公開: 探して加える. 予定あり・なしのみは内容を伏せ、探しても出ない. 公開をやめると見えなくなる") {
    // 空き時間の検索は過去の時間を除くので、ずっと先の日（2099-12-01 は火曜日）で確かめる
    val dec = "/api/events?from=2099-12-01&to=2099-12-02&tz=Asia/Tokyo"
    for {
      a <- login("石井 五郎", "ishii@team.example.com")
      b <- login("森 六子", "mori@team.example.com")
      cal <- call(a, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.head)
      _ = assertEquals((cal.primary, cal.teamAccess), (true, TeamAccess.Busy))
      _ <- call(
        a,
        Method.POST,
        "/api/events",
        Some(EventReq(
          cal.id,
          "人事面談",
          "評価の話",
          "会議室B",
          false,
          "2099-12-01T01:00:00Z",
          "2099-12-01T02:00:00Z",
          "Asia/Tokyo",
          None,
          Some(Recurrence(Recurrence.Weekly)),
          Nil,
          Nil,
          None
        ).asJson)
      ).flatMap(json[EventDto])
      found <- call(b, Method.GET, "/api/team/calendars?q=ishii").flatMap(json[List[TeamCalendarDto]])
      _ = assertEquals(found.map(c => (c.id, c.access, c.added)), List((cal.id, TeamAccess.Busy, false)))
      added <- call(b, Method.POST, s"/api/team/calendars/${cal.id}").flatMap(json[CalendarDto])
      _ = assertEquals((added.role, added.viaTeam), (CalRole.Busy, true))
      // 自分のカレンダーと同じ色にならない
      _ = assertNotEquals(added.displayColor, Palette.Default)
      // 予定あり・なしのみ: 時間だけ見え、題名・場所・説明は伏せる. 題名で探しても出ない. 共有の相手は見えない
      os <- call(b, Method.GET, dec).flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(
        os.map(o => (o.title, o.location, o.busy, o.canEdit, o.start)),
        List((TeamAccess.BusyTitle, "", true, false, "2099-12-01T01:00:00Z"))
      )
      ev <- call(b, Method.GET, s"/api/events/${os.head.eventId}").flatMap(json[EventDto])
      _ = assertEquals(
        (ev.title, ev.description, ev.recurrence, ev.attendees, ev.busy),
        (TeamAccess.BusyTitle, "", None, Nil, true)
      )
      sr <- call(b, Method.GET, "/api/events/search?q=%E9%9D%A2%E8%AB%87").flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(sr, Nil)
      ms <- call(b, Method.GET, s"/api/calendars/${cal.id}/members")
      _ = assertEquals(ms.status, Status.Forbidden)
      // MCP の空き時間: 自分だけなら空いているが、石井さんと一緒なら 10:00〜11:00 が埋まっている
      tk <- call(
        b,
        Method.POST,
        "/api/tokens",
        Some(ApiTokenReq("mcp", TokenScope.Read, None).asJson)
      ).flatMap(json[ApiTokenCreated])
      free = (people: List[String]) =>
        mcp(
          tk.token,
          "find_free_time",
          Json.obj(
            "from" -> "2099-12-01".asJson,
            "to" -> "2099-12-01".asJson,
            "durationMinutes" -> 60.asJson,
            "dayStart" -> "09:00".asJson,
            "dayEnd" -> "12:00".asJson,
            "people" -> people.asJson
          )
        )
      (f1, _) <- free(Nil)
      _ = assert(f1.contains("09:00–12:00"), f1)
      (f2, _) <- free(List("ishii@team.example.com"))
      _ = assert(f2.contains("09:00–10:00") && f2.contains("11:00–12:00") && !f2.contains("09:00–12:00"), f2)
      // 詳細を公開すると内容が見える
      _ <- call(
        a,
        Method.PUT,
        s"/api/calendars/${cal.id}",
        Some(CalendarReq(cal.name, cal.color, "", Some(TeamAccess.View)).asJson)
      ).flatMap(json[CalendarDto])
      os2 <- call(b, Method.GET, dec).flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(os2.map(o => (o.title, o.location, o.busy)), List(("人事面談", "会議室B", false)))
      // 公開をやめると一覧からも予定からも消える
      _ <- call(
        a,
        Method.PUT,
        s"/api/calendars/${cal.id}",
        Some(CalendarReq(cal.name, cal.color, "", Some(TeamAccess.None)).asJson)
      ).flatMap(json[CalendarDto])
      cs <- call(b, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
      _ = assert(!cs.exists(_.id == cal.id), cs)
      os3 <- call(b, Method.GET, dec).flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(os3, Nil)
      gone <- call(b, Method.GET, "/api/team/calendars?q=ishii").flatMap(json[List[TeamCalendarDto]])
      _ = assertEquals(gone, Nil)
      re <- call(b, Method.POST, s"/api/team/calendars/${cal.id}")
      _ = assertEquals(re.status, Status.NotFound)
    } yield ()
  }

  test("公開リンク: ログインしない人が閲覧できる. 予定あり・なしのみは伏せる. ゲストは出さない. 作り直し・停止で前のリンクは使えない") {
    val dec = "/events?from=2026-12-01&to=2026-12-02&tz=Asia/Tokyo"
    for {
      a <- login("村上 七海", "murakami@public.example.com")
      b <- login("井上 八郎", "inoue@public.example.com")
      bMe <- call(b, Method.GET, "/api/me").flatMap(json[MeDto])
      cal <- call(a, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.head)
      ev <- call(
        a,
        Method.POST,
        "/api/events",
        Some(EventReq(
          cal.id,
          "採用面接",
          "候補者A",
          "応接室",
          false,
          "2026-12-01T05:00:00Z",
          "2026-12-01T06:00:00Z",
          "Asia/Tokyo",
          None,
          None,
          List(bMe.id),
          Nil,
          None
        ).asJson)
      ).flatMap(json[EventDto])
      // 所有者でなければ公開できない
      no <- call(b, Method.POST, s"/api/calendars/${cal.id}/public", Some(PublicLinkReq(CalRole.Busy).asJson))
      _ = assertEquals(no.status, Status.NotFound)
      pub <- call(
        a,
        Method.POST,
        s"/api/calendars/${cal.id}/public",
        Some(PublicLinkReq(CalRole.Busy).asJson)
      ).flatMap(json[CalendarDto])
      ln = pub.publicLink.getOrElse(fail("no link"))
      token = ln.pageUrl.split("/p/").last
      _ = assertEquals((ln.access, ln.icsUrl.endsWith(s"/ics/$token.ics")), (CalRole.Busy, true))
      // ログインせずに（Cookie なしで）見る. 予定あり・なしのみは伏せる
      pc <- call("", Method.GET, s"/api/public/$token").flatMap(json[PublicCalendarDto])
      _ = assertEquals((pc.name, pc.owner.name, pc.owner.email, pc.access), (cal.name, "村上 七海", None, CalRole.Busy))
      os <- call("", Method.GET, s"/api/public/$token$dec").flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(
        os.map(o => (o.title, o.location, o.busy, o.canEdit, o.guests)),
        List((TeamAccess.BusyTitle, "", true, false, 0))
      )
      ics1 <- call("", Method.GET, s"/ics/$token.ics").flatMap(_.bodyText.compile.string)
      _ = assert(
        ics1.contains(s"SUMMARY:${TeamAccess.BusyTitle}\r\n") && !ics1.contains("採用面接") && !ics1.contains("応接室"),
        ics1
      )
      // 詳細を公開: 題名・場所は見えるが、ゲストは出さない
      _ <- call(
        a,
        Method.POST,
        s"/api/calendars/${cal.id}/public",
        Some(PublicLinkReq(CalRole.View).asJson)
      ).flatMap(json[CalendarDto])
      os2 <- call("", Method.GET, s"/api/public/$token$dec").flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(os2.map(o => (o.title, o.location, o.busy, o.guests)), List(("採用面接", "応接室", false, 0)))
      d <- call("", Method.GET, s"/api/public/$token/events/${ev.id}").flatMap(json[EventDto])
      _ = assertEquals((d.title, d.attendees, d.canEdit, d.organizer.email), ("採用面接", Nil, false, None))
      // ほかのカレンダーの予定は、このリンクでは見えない
      other <- call(b, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.find(_.primary).get)
      oe <- call(
        b,
        Method.POST,
        "/api/events",
        Some(EventReq(
          other.id,
          "私用",
          "",
          "",
          false,
          "2026-12-01T07:00:00Z",
          "2026-12-01T08:00:00Z",
          "Asia/Tokyo",
          None,
          None,
          Nil,
          Nil,
          None
        ).asJson)
      ).flatMap(json[EventDto])
      x <- call("", Method.GET, s"/api/public/$token/events/${oe.id}")
      _ = assertEquals(x.status, Status.NotFound)
      // 作り直すと前のリンクは使えない. やめるとどれも使えない
      re <- call(
        a,
        Method.POST,
        s"/api/calendars/${cal.id}/public",
        Some(PublicLinkReq(CalRole.View, regenerate = true).asJson)
      ).flatMap(json[CalendarDto])
      token2 = re.publicLink.map(_.pageUrl.split("/p/").last).getOrElse(fail("no link"))
      _ = assertNotEquals(token2, token)
      old <- call("", Method.GET, s"/api/public/$token")
      _ = assertEquals(old.status, Status.NotFound)
      st <- call(a, Method.DELETE, s"/api/calendars/${cal.id}/public").flatMap(json[CalendarDto])
      _ = assertEquals(st.publicLink, None)
      gone <- call("", Method.GET, s"/api/public/$token2$dec")
      _ = assertEquals(gone.status, Status.NotFound)
      icsG <- call("", Method.GET, s"/ics/$token2.ics")
      _ = assertEquals(icsG.status, Status.NotFound)
    } yield ()
  }

  /** 本文を画像などのバイト列で送る. */
  private def upload(token: String, path: String, data: Array[Byte]): IO[Response[IO]] = {
    val (_, app, _) = fixture()
    app.run(Request[IO](Method.PUT, Uri.unsafeFromString(path)).withBodyStream(fs2.Stream.emits(data))
      .putHeaders(Cookie(RequestCookie("skuaka_session", token)), Header.Raw(CIString("X-Skuaka"), "1")))
  }

  test("アイコン: 画像を保存すると URL に版が付き、ほかの人からも見える. 画像でないもの・大きすぎるものは断る. 消すと元に戻る") {
    val png = Array(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a).map(_.toByte) ++ Array.fill[Byte](100)(7)
    for {
      a <- login("岡田 九子", "okada@avatar.example.com")
      b <- login("西村 十郎", "nishimura@avatar.example.com")
      me0 <- call(a, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assertEquals((me0.avatarUploaded, me0.avatarUrl), (false, None))
      me1 <- upload(a, "/api/me/avatar", png).flatMap(json[MeDto])
      _ = assertEquals((me1.avatarUploaded, me1.avatarUrl), (true, Some(s"/api/users/${me0.id}/avatar?v=1")))
      me2 <- upload(a, "/api/me/avatar", png).flatMap(json[MeDto])
      _ = assertEquals(me2.avatarUrl, Some(s"/api/users/${me0.id}/avatar?v=2"))
      // ほかの人から: 検索の結果に URL が出て、画像を読める
      found <- call(b, Method.GET, "/api/users?q=okada").flatMap(json[List[UserBrief]])
      _ = assertEquals(found.map(_.avatarUrl), List(me2.avatarUrl))
      img <- call(b, Method.GET, s"/api/users/${me0.id}/avatar")
      bytes <- img.body.compile.to(Array)
      _ = assertEquals(
        (img.status, img.contentType.map(c => s"${c.mediaType.mainType}/${c.mediaType.subType}"), bytes.toList),
        (Status.Ok, Some("image/png"), png.toList)
      )
      _ = assert(img.headers.get(CIString("X-Content-Type-Options")).isDefined)
      // ログインしていなければ読めない
      anon <- call("", Method.GET, s"/api/users/${me0.id}/avatar")
      _ = assertEquals(anon.status, Status.Unauthorized)
      // SVG（スクリプトを含められる）・画像でないもの・大きすぎるものは断る
      svg <- upload(
        a,
        "/api/me/avatar",
        """<svg xmlns="http://www.w3.org/2000/svg"><script>alert(1)</script></svg>""".getBytes("UTF-8")
      )
      _ = assertEquals(svg.status, Status.UnsupportedMediaType)
      big <- upload(a, "/api/me/avatar", png ++ Array.fill[Byte](AvatarImage.MaxBytes)(0))
      _ = assertEquals(big.status, Status.PayloadTooLarge)
      // 消すと元に戻る（画像も読めなくなる）
      me3 <- call(a, Method.DELETE, "/api/me/avatar").flatMap(json[MeDto])
      _ = assertEquals((me3.avatarUploaded, me3.avatarUrl), (false, None))
      gone <- call(b, Method.GET, s"/api/users/${me0.id}/avatar")
      _ = assertEquals(gone.status, Status.NotFound)
    } yield ()
  }

  /** skaka との連携: 許可の画面へ移り、戻ってきたらトークンを保存する. */
  private def connectSkaka(a: String): IO[Unit] = connect(a, "skaka", skakaUrl)

  private def connect(a: String, p: String, url: String): IO[Unit] =
    for {
      r1 <- call(a, Method.GET, s"/api/integrations/$p/connect?returnTo=/settings")
      _ = assertEquals(r1.status, Status.Found)
      auth = location(r1)
      _ = assertEquals(
        (
          auth.renderString.startsWith(s"$url/oauth/authorize?"),
          auth.params.get("client_id"),
          auth.params.get("scope"),
          auth.params.get("code_challenge_method"),
          auth.params.get("redirect_uri")
        ),
        (
          true,
          Some("skuaka"),
          Some("read write"),
          Some("S256"),
          Some(s"${apiCfg.publicUrl}/api/integrations/$p/callback")
        )
      )
      st = auth.params("state")
      r2 <- call(a, Method.GET, s"/api/integrations/$p/callback?code=good-code&state=$st")
      _ = assertEquals(location(r2).renderString, s"/settings?integration=$p&result=connected")
      // 同じ state は2回使えない
      r3 <- call(a, Method.GET, s"/api/integrations/$p/callback?code=good-code&state=$st")
      _ = assertEquals(location(r3).renderString, s"/settings?integration=$p&result=error")
    } yield ()

  test("Web 会議（skaka）: 連携すると予定に会議室を付けられる. 題名・日時を変えると会議室にも伝える. 失効したら連携が切れる. やめると失効させる") {
    val (_, _, xa) = fixture()
    def status(t: String) = call(t, Method.GET, "/api/integrations/skaka").flatMap(json[LinkStatusDto])
    def ev(cal: UUID, title: String, loc: String, meeting: Boolean) =
      EventReq(
        cal,
        title,
        "",
        loc,
        false,
        "2026-12-03T01:00:00Z",
        "2026-12-03T02:00:00Z",
        "Asia/Tokyo",
        None,
        None,
        Nil,
        Nil,
        None,
        Option.when(meeting)(true)
      )
    def calls = { val xs = skakaCalls.toArray.toList.map(_.toString); skakaCalls.clear(); xs }
    for {
      a <- login("小川 十一", "ogawa@skaka.example.com")
      cfgD <- call(a, Method.GET, "/api/client-config").flatMap(json[ClientConfigDto])
      _ = assertEquals(cfgD.skakaUrl, Some(skakaUrl))
      s0 <- status(a)
      _ = assertEquals(s0, LinkStatusDto(true, false, Some(skakaUrl)))
      cal <- call(a, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.head)
      // 連携していなければ、予定は保存して理由を返す
      e0 <- call(a, Method.POST, "/api/events", Some(ev(cal.id, "未連携", "", true).asJson)).flatMap(json[EventDto])
      _ = assert(e0.meetingError.exists(_.contains("連携していません")) && e0.location == "", e0)
      _ = calls
      _ <- connectSkaka(a)
      _ = assertEquals(calls, List(s"token good-code ${apiCfg.publicUrl}/api/integrations/skaka/callback"))
      s1 <- status(a)
      _ = assert(s1.connected)
      // トークンは暗号化して保存する
      enc <- sql"select token_enc from integration_token".query[String].to[List].transact(xa)
      _ = assert(enc.nonEmpty && enc.forall(e => e.startsWith(box.currentPrefix) && !e.contains("skaka_test")), enc)
      // 会議室を付ける（場所に URL を足す）
      e1 <- call(a, Method.POST, "/api/events", Some(ev(cal.id, "設計レビュー", "会議室A", true).asJson)).flatMap(json[EventDto])
      url = s"$skakaUrl/r/room-1"
      _ = assertEquals((e1.location, e1.meetingError), (s"会議室A / $url", None))
      c1 = calls
      _ = assert(
        c1.size == 1 && c1.head.startsWith("POST /api/rooms ") && c1.head.contains(s""""eventId":"${e1.id}"""") &&
          c1.head.contains(""""name":"設計レビュー"""") && c1.head.contains(""""start":"2026-12-03T01:00:00Z""""),
        c1
      )
      // 題名を変えると会議室の予定の写しも変える. 説明だけなら伝えない. 付け済みなら作り直さない
      e2 <- call(
        a,
        Method.PUT,
        s"/api/events/${e1.id}",
        Some(ev(cal.id, "設計レビュー（2回目）", e1.location, true).copy(version = Some(e1.version)).asJson)
      )
        .flatMap(json[EventDto])
      c2 = calls
      _ = assert(
        c2.size == 1 && c2.head.startsWith("PUT /api/rooms/room-1/event ") && c2.head.contains("設計レビュー（2回目）"),
        c2
      )
      _ <- call(
        a,
        Method.PUT,
        s"/api/events/${e1.id}",
        Some(ev(cal.id, "設計レビュー（2回目）", e1.location, false)
          .copy(description = "資料あり", version = Some(e2.version)).asJson)
      ).flatMap(json[EventDto])
      _ = assertEquals(calls, Nil)
      // skaka でトークンが失効したら、連携が切れたと扱う
      _ = skakaValid.set(false)
      e3 <- call(a, Method.POST, "/api/events", Some(ev(cal.id, "失効後", "", true).asJson)).flatMap(json[EventDto])
      _ = assert(e3.meetingError.exists(_.contains("連携が切れました")), e3)
      s2 <- status(a)
      _ = assert(!s2.connected)
      // 連携し直してからやめると、skaka のトークンも失効させる
      _ <- connectSkaka(a)
      _ = calls
      del <- call(a, Method.DELETE, "/api/integrations/skaka/connection")
      _ = assertEquals(del.status, Status.NoContent)
      _ = assertEquals(calls, List("revoke skaka_test"))
      s3 <- status(a)
      _ = assert(!s3.connected)
    } yield ()
  }

  // ---------------------------------------------------------------- 兄弟のサービスへの認可（OAuth）

  private val verifier = "v" * 50
  private val challenge = sbirds.auth.Crypto.pkceChallenge(verifier)

  private def authorizeUri(client: String = "skakapo",
                           redirect: String = kakapoCb,
                           scope: String = "read write",
                           method: String = "S256"): String = {
    def e(v: String) = java.net.URLEncoder.encode(v, "UTF-8")
    s"/oauth/authorize?response_type=code&client_id=${e(client)}&redirect_uri=${e(redirect)}&scope=${e(scope)}&state=st1" +
      s"&code_challenge=$challenge&code_challenge_method=$method"
  }

  private def tokenReq(form: (String, String)*)(client: String = "skakapo",
                                                secret: String = "skakapo-test-secret-0123456789"): IO[Response[IO]] =
    fixture()._2.run(Request[IO](Method.POST, uri"/oauth/token").withEntity(UrlForm(form*))
      .putHeaders(org.http4s.headers.Authorization(BasicCredentials(client, secret))))

  /** ログインしたユーザーが許可して、トークンの応答（JSON）を受け取る. */
  private def grant(session: String, scope: String): IO[Json] = {
    val app = fixture()._2
    for {
      pg <- app.run(Request[IO](
        Method.GET,
        Uri.unsafeFromString(authorizeUri(scope = scope))
      ).putHeaders(Cookie(RequestCookie("skuaka_session", session))))
      _ = assertEquals(pg.status, Status.Ok)
      html <- pg.bodyText.compile.string
      _ = assert(html.contains("skakapo") && html.contains("<code>read</code>"), html)
      _ = assertEquals(html.contains("<code>write</code>"), scope.contains("write"))
      csrf = pg.cookies.find(_.name == "skuaka_oauth_csrf").map(_.content).getOrElse(fail("no csrf cookie"))
      form = UrlForm(List(
        "response_type" -> "code",
        "client_id" -> "skakapo",
        "redirect_uri" -> kakapoCb,
        "scope" -> scope,
        "state" -> "st1",
        "code_challenge" -> challenge,
        "code_challenge_method" -> "S256",
        "csrf" -> csrf,
        "decision" -> "allow"
      )*)
      // CSRF の値が合わなければ許可しない
      bad <- app.run(Request[IO](Method.POST, uri"/oauth/authorize").withEntity(form)
        .putHeaders(Cookie(RequestCookie("skuaka_session", session), RequestCookie("skuaka_oauth_csrf", "nope"))))
      _ = assertEquals(bad.status, Status.BadRequest)
      ok <- app.run(Request[IO](Method.POST, uri"/oauth/authorize").withEntity(form)
        .putHeaders(Cookie(RequestCookie("skuaka_session", session), RequestCookie("skuaka_oauth_csrf", csrf))))
      _ = assertEquals(ok.status, Status.Found)
      cb = location(ok)
      _ = assert(cb.renderString.startsWith(kakapoCb + "?"), cb.renderString)
      _ = assertEquals(cb.params.get("state"), Some("st1"))
      code = cb.params.getOrElse("code", fail("no code"))
      // 違う verifier・違う redirect_uri は invalid_grant（コードはそこで使用済みになる）
      wrong <- tokenReq(
        "grant_type" -> "authorization_code",
        "code" -> code,
        "redirect_uri" -> kakapoCb,
        "code_verifier" -> ("w" * 50)
      )()
      _ = assertEquals(wrong.status, Status.BadRequest)
      pg2 <- app.run(Request[IO](
        Method.GET,
        Uri.unsafeFromString(authorizeUri(scope = scope))
      ).putHeaders(Cookie(RequestCookie("skuaka_session", session))))
      csrf2 = pg2.cookies.find(_.name == "skuaka_oauth_csrf").map(_.content).getOrElse(fail("no csrf cookie"))
      ok2 <- app.run(Request[IO](
        Method.POST,
        uri"/oauth/authorize"
      ).withEntity(UrlForm(form.values.updated("csrf", cats.data.Chain(csrf2))))
        .putHeaders(Cookie(RequestCookie("skuaka_session", session), RequestCookie("skuaka_oauth_csrf", csrf2))))
      code2 = location(ok2).params.getOrElse("code", fail("no code"))
      badc <- tokenReq(
        "grant_type" -> "authorization_code",
        "code" -> code2,
        "redirect_uri" -> kakapoCb,
        "code_verifier" -> verifier
      )(secret = "wrong-secret-0123456789")
      _ = assertEquals(badc.status, Status.Unauthorized)
      tok <- tokenReq(
        "grant_type" -> "authorization_code",
        "code" -> code2,
        "redirect_uri" -> kakapoCb,
        "code_verifier" -> verifier
      )().flatMap(json[Json])
      // 同じコードは2回使えない
      again <- tokenReq(
        "grant_type" -> "authorization_code",
        "code" -> code2,
        "redirect_uri" -> kakapoCb,
        "code_verifier" -> verifier
      )()
      _ = assertEquals(again.status, Status.BadRequest)
    } yield tok
  }

  test("stui: 連携してチャンネルを選び、予定の追加・変更・削除・テストを通知先（stui のチャンネル・受信 Webhook・Webhook）に送る. 権限と入力を確かめる") {
    def calls = { val xs = stuiCalls.toArray.toList.map(_.toString); stuiCalls.clear(); xs }
    // 予定の保存の後に裏で積むので、少し待ってから送信待ちを送る
    def flush = IO.sleep(300.millis) *> hookService.store.process(50)(hookService.send).void
    def ev(cal: UUID, title: String, version: Option[Int] = None) =
      EventReq(
        cal,
        title,
        "",
        "会議室B",
        false,
        "2026-12-04T01:00:00Z",
        "2026-12-04T02:00:00Z",
        "Asia/Tokyo",
        None,
        None,
        Nil,
        Nil,
        version
      )
    def hookReq(kind: String, url: String = "", events: List[String] = HookEvent.all, ch: Option[String] = None) =
      Some(HookReq(kind, "", url, events, true, ch).asJson)
    for {
      a <- login("森 十二", "mori@stui.example.com")
      b <- login("林 十三", "hayashi@stui.example.com")
      s0 <- call(a, Method.GET, "/api/integrations/stui").flatMap(json[LinkStatusDto])
      _ = assertEquals(s0, LinkStatusDto(true, false, Some(stuiUrl)))
      cal <- call(a, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.head)
      hooksPath = s"/api/calendars/${cal.id}/hooks"
      // 連携していなければ、チャンネルを選べない
      r0 <- call(a, Method.POST, hooksPath, hookReq(HookKind.Stui, ch = Some("c1")))
      r0Code <- errorCode(r0)
      _ = assertEquals((r0.status, r0Code), (Status.Conflict, Some(ErrorCode.StuiNotConnected.code)))
      r0c <- call(a, Method.GET, "/api/integrations/stui/channels")
      _ = assertEquals(r0c.status, Status.Conflict)
      _ <- connect(a, "stui", stuiUrl)
      chs <- call(a, Method.GET, "/api/integrations/stui/channels").flatMap(json[List[StuiChannelDto]])
      _ = assertEquals(chs, List(StuiChannelDto("c1", "general", "public")))
      // 参加していない（一覧にない）チャンネルは選べない
      r1 <- call(a, Method.POST, hooksPath, hookReq(HookKind.Stui, ch = Some("c2")))
      r1Code <- errorCode(r1)
      _ = assertEquals((r1.status, r1Code), (Status.BadRequest, Some(ErrorCode.HookChannelNotJoined.code)))
      h1 <- call(a, Method.POST, hooksPath, hookReq(HookKind.Stui, ch = Some("c1"))).flatMap(json[List[HookDto]])
      _ = assertEquals(
        h1.map(h => (h.name, h.channelName, h.owner.map(_.name))),
        List(("stui #general", Some("general"), Some("森 十二")))
      )
      h2 <- call(a, Method.POST, hooksPath, hookReq(HookKind.StuiHook, s"$stuiUrl/hooks/abc", List(HookEvent.Created)))
        .flatMap(json[List[HookDto]])
      // stui の受信 Webhook の URL は伏せて返す（ホストと末尾の 4 文字）
      _ = assertEquals(h2.find(_.kind == HookKind.StuiHook).map(_.url), Some("http://stui.test/…/abc"))
      // 形の違う URL・https 以外・送るできごとなしは断る
      bad <- List(
        hookReq(HookKind.StuiHook, s"$stuiUrl/api/hooks"),
        hookReq(HookKind.Url, "ftp://hooks.test/recv"),
        hookReq(HookKind.Url, "http://hooks.test/recv", Nil),
        hookReq("other", "http://hooks.test/recv")
      ).traverse(b =>
        call(a, Method.POST, hooksPath, b).flatMap(r => errorCode(r).map(r.status -> _))
      )
      // 原因ごとのコード
      _ = assertEquals(
        bad,
        List(
          ErrorCode.HookStuiUrlInvalid,
          ErrorCode.HookUrlSchemeInvalid,
          ErrorCode.HookEventsRequired,
          ErrorCode.HookKindInvalid
        ).map(c => Status.BadRequest -> Some(c.code))
      )
      h3 <- call(
        a,
        Method.POST,
        hooksPath,
        hookReq(HookKind.Url, "http://hooks.test/recv", List(HookEvent.Created, HookEvent.Deleted))
      )
        .flatMap(json[List[HookDto]])
      urlHook = h3.find(_.kind == HookKind.Url).get
      // 署名の秘密の値は、作ったときの応答でだけ返す（ほかの通知先・一覧では空）
      _ = assert(urlHook.secret.length >= 24 && urlHook.url == "http://hooks.test/recv" && urlHook.hasSecret, urlHook)
      _ = assertEquals(h3.filter(_.id != urlHook.id).map(_.secret).filter(_.nonEmpty), Nil)
      again <- call(a, Method.GET, hooksPath).flatMap(json[List[HookDto]])
      _ = assertEquals(
        again.map(h => (h.kind, h.secret, h.hasSecret)).find(_._1 == HookKind.Url),
        Some((HookKind.Url, "", true))
      )
      // 閲覧だけの人は通知先を見られない. 変更の権限があれば見られる
      _ <- call(
        a,
        Method.POST,
        s"/api/calendars/${cal.id}/members",
        Some(MemberReq("hayashi@stui.example.com", CalRole.View).asJson)
      )
      rb <- call(b, Method.GET, hooksPath)
      _ = assertEquals(rb.status, Status.Forbidden)
      rb2 <- call(b, Method.DELETE, s"/api/hooks/${urlHook.id}")
      _ = assertEquals(rb2.status, Status.Forbidden)
      _ <- call(
        a,
        Method.POST,
        s"/api/calendars/${cal.id}/members",
        Some(MemberReq("hayashi@stui.example.com", CalRole.Edit).asJson)
      )
      hb <- call(b, Method.GET, hooksPath).flatMap(json[List[HookDto]])
      _ = assertEquals(hb.size, 3)
      // 予定の追加: 3つとも送る
      _ = calls
      e1 <- call(a, Method.POST, "/api/events", Some(ev(cal.id, "週次定例").asJson)).flatMap(json[EventDto])
      _ <- flush
      c1 = calls
      _ = assert(
        c1.exists(c =>
          c.startsWith("notify ") && c.contains(""""channel":"c1"""") && c.contains("🆕 週次定例") &&
            c.contains(s"/?event=${e1.id}&date=2026-12-04") && c.contains("12月4日（金） 10:00〜11:00") &&
            c.contains("📍 会議室B")
        ),
        c1
      )
      _ = assert(
        c1.exists(c => c.startsWith("hook abc ") && c.contains("🆕 週次定例") && c.contains(""""username":"skuaka"""")),
        c1
      )
      recv = c1.find(_.startsWith("recv ")).getOrElse(fail(c1.toString)).split(" ", 4)
      _ = assertEquals(recv(1), HookEvent.Created)
      body = io.circe.parser.parse(recv(3)).toOption.get
      _ = assertEquals(recv(2), "sha256=" + sbirds.auth.Crypto.hmacHex(urlHook.secret, recv(3).getBytes("UTF-8")))
      _ = assertEquals(
        (
          body.hcursor.get[String]("type"),
          body.hcursor.downField("event").get[String]("title"),
          body.hcursor.downField("calendar").get[String]("name"),
          body.hcursor.downField("actor").get[String]("name")
        ),
        (Right(HookEvent.Created), Right("週次定例"), Right(cal.name), Right("森 十二"))
      )
      // 変更: stui のチャンネルだけ（受信 Webhook は追加だけ、Webhook は追加と削除だけを選んだ）
      _ <- call(
        a,
        Method.PUT,
        s"/api/events/${e1.id}",
        Some(ev(cal.id, "週次定例（変更）", Some(e1.version)).asJson)
      ).flatMap(json[EventDto])
      _ <- flush
      c2 = calls
      _ = assert(c2.size == 1 && c2.head.contains("✏️ 週次定例（変更）") && c2.head.contains("森 十二 さんが"), c2)
      // テストの送信は、その通知先だけ
      rt <- call(a, Method.POST, s"/api/hooks/${urlHook.id}/test")
      _ = assertEquals(rt.status, Status.Accepted)
      _ <- flush
      c3 = calls
      _ = assert(c3.size == 1 && c3.head.startsWith(s"recv ${HookEvent.Ping} "), c3)
      // 削除: stui のチャンネルと Webhook
      _ <- call(a, Method.DELETE, s"/api/events/${e1.id}")
      _ <- flush
      c4 = calls
      _ = assert(
        c4.size == 2 && c4.exists(c => c.startsWith("notify ") && c.contains("🗑")) &&
          c4.exists(_.startsWith(s"recv ${HookEvent.Deleted} ")),
        c4
      )
      ds <- call(a, Method.GET, s"/api/hooks/${urlHook.id}/deliveries").flatMap(json[List[HookDeliveryDto]])
      _ = assert(ds.size == 3 && ds.forall(_.done), ds)
      // stui で失効したら、送り直さずに諦め、理由を残す. 設定した人の連携は外れる
      _ = stuiValid.set(false)
      e2 <- call(a, Method.POST, "/api/events", Some(ev(cal.id, "失効後").asJson)).flatMap(json[EventDto])
      _ <- flush
      hs <- call(a, Method.GET, hooksPath).flatMap(json[List[HookDto]])
      last = hs.find(_.kind == HookKind.Stui).flatMap(_.last)
      _ = assert(last.exists(d => d.failed && d.statusCode.contains(401) && d.error.exists(_.contains("連携"))), last)
      s1 <- call(a, Method.GET, "/api/integrations/stui").flatMap(json[LinkStatusDto])
      _ = assert(!s1.connected)
      // 消す
      rd <- call(a, Method.DELETE, s"/api/hooks/${urlHook.id}")
      _ = assertEquals(rd.status, Status.NoContent)
      _ = stuiValid.set(true)
    } yield ()
  }

  test("個人の設定: stui の DM で受け取る通知（リマインダー・招待）を変えられる") {
    for {
      a <- login("森 十四", "mori14@stui.example.com")
      m0 <- call(a, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assertEquals((m0.chatReminders, m0.chatInvites), (true, true))
      m1 <-
        call(a, Method.PATCH, "/api/me", Some(UpdateMeReq(None, None, Some(false), None).asJson)).flatMap(json[MeDto])
      _ = assertEquals((m1.chatReminders, m1.chatInvites, m1.name), (false, true, "森 十四"))
    } yield ()
  }

  test("OAuth: 未ログインはログインへ 302. 知らない client・違う redirect_uri は 400. 許していないスコープは invalid_scope. PKCE は S256 だけ") {
    val app = fixture()._2
    def get(u: String) = app.run(Request[IO](Method.GET, Uri.unsafeFromString(u)))
    for {
      r1 <- get(authorizeUri())
      _ = assertEquals(r1.status, Status.Found)
      l1 = location(r1)
      _ = assertEquals(l1.path.renderString, "/auth/login")
      // ログインの後は、同じ認可の要求に戻る
      _ = assert(l1.params.get("returnTo").exists(_.startsWith("/oauth/authorize?")), l1.renderString)
      _ = assertEquals(SafePath.of(l1.params.get("returnTo")), l1.params("returnTo"))
      r2 <- get(authorizeUri(client = "nobody"))
      _ = assertEquals(r2.status, Status.BadRequest)
      r3 <- get(authorizeUri(redirect = "https://evil.example.com/cb"))
      _ = assertEquals(r3.status, Status.BadRequest)
      r4 <- get(authorizeUri(client = "reader", redirect = "http://localhost:5200/cb", scope = "read write"))
      _ = assertEquals(r4.status, Status.Found)
      _ = assertEquals(location(r4).params.get("error"), Some("invalid_scope"))
      r5 <- get(authorizeUri(scope = "read admin"))
      _ = assertEquals(location(r5).params.get("error"), Some("invalid_scope"))
      r6 <- get(authorizeUri(method = "plain"))
      _ = assertEquals(location(r6).params.get("error"), Some("invalid_request"))
      r7 <- tokenReq(
        "grant_type" -> "authorization_code",
        "code" -> "x",
        "redirect_uri" -> kakapoCb,
        "code_verifier" -> verifier
      )(client = "nobody")
      _ = assertEquals(r7.status, Status.Unauthorized)
    } yield ()
  }

  test("OAuth: 許可 → コード → トークンで /mcp と REST API を使える. refresh token で更新すると前のものは使えない. 設定の画面から取り消せる") {
    for {
      a <- login("小林 五郎", "kobayashi@example.com")
      tok <- grant(a, "read write")
      at = tok.hcursor.get[String]("access_token").getOrElse(fail(tok.noSpaces))
      rt = tok.hcursor.get[String]("refresh_token").getOrElse(fail(tok.noSpaces))
      _ = assertEquals(tok.hcursor.get[String]("scope").toOption, Some("read write"))
      _ = assertEquals(tok.hcursor.get[Long]("expires_in").toOption, Some(3600L))
      tl <- bearer(
        at,
        Method.POST,
        "/mcp",
        Some(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 1.asJson, "method" -> "tools/list".asJson))
      ).flatMap(json[Json])
      names = tl.hcursor.downField(
        "result"
      ).downField("tools").as[List[Json]].getOrElse(Nil).flatMap(_.hcursor.get[String]("name").toOption)
      _ = assert(names.contains("create_event"), tl.noSpaces)
      (c1, e1) <- mcp(
        at,
        "create_event",
        Json.obj("title" -> "連携から".asJson, "start" -> "2026-12-03T10:00".asJson, "end" -> "2026-12-03T11:00".asJson)
      )
      _ = assert(!e1, c1)
      me <- bearer(at, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assertEquals(me.name, "小林 五郎")
      // 連携のトークンでトークンの管理はできない
      tk <- bearer(at, Method.GET, "/api/tokens")
      _ = assertEquals(tk.status, Status.Forbidden)
      // 更新: 新しいトークンが使え、前のトークンと refresh token は使えない
      nt <- tokenReq("grant_type" -> "refresh_token", "refresh_token" -> rt)().flatMap(json[Json])
      at2 = nt.hcursor.get[String]("access_token").getOrElse(fail(nt.noSpaces))
      rt2 = nt.hcursor.get[String]("refresh_token").getOrElse(fail(nt.noSpaces))
      _ = assertEquals(nt.hcursor.get[String]("scope").toOption, Some("read write"))
      old <- bearer(at, Method.GET, "/api/me")
      _ = assertEquals(old.status, Status.Unauthorized)
      reuse <- tokenReq("grant_type" -> "refresh_token", "refresh_token" -> rt)()
      _ = assertEquals(reuse.status, Status.BadRequest)
      // 別のクライアントは、ほかのクライアントの refresh token を使えない
      other <- tokenReq(
        "grant_type" -> "refresh_token",
        "refresh_token" -> rt2
      )(client = "reader", secret = "reader-test-secret-0123456789")
      _ = assertEquals(other.status, Status.BadRequest)
      ok2 <- bearer(at2, Method.GET, "/api/me")
      _ = assertEquals(ok2.status, Status.Ok)
      // 設定の画面: 連携として出て、取り消すと使えなくなる（refresh token も）
      list <- call(a, Method.GET, "/api/tokens").flatMap(json[List[ApiTokenDto]])
      link = list.find(_.oauthClient.contains("skakapo")).getOrElse(fail(list.toString))
      _ = assertEquals((link.name, link.scope, list.size), ("skakapo 連携", TokenScope.Write, 1))
      del <- call(a, Method.DELETE, s"/api/tokens/${link.id}")
      _ = assertEquals(del.status, Status.NoContent)
      gone <- bearer(at2, Method.GET, "/api/me")
      _ = assertEquals(gone.status, Status.Unauthorized)
      dead <- tokenReq("grant_type" -> "refresh_token", "refresh_token" -> rt2)()
      _ = assertEquals(dead.status, Status.BadRequest)
    } yield ()
  }

  test("OAuth: read だけのトークンでは書き込みを拒む（REST API も MCP も）. 許可し直すと前のトークンは失効する. revoke で失効させられる") {
    for {
      a <- login("中村 六子", "nakamura@example.com")
      tok <- grant(a, "read")
      at = tok.hcursor.get[String]("access_token").getOrElse(fail(tok.noSpaces))
      _ = assertEquals(tok.hcursor.get[String]("scope").toOption, Some("read"))
      cals <- bearer(at, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
      cal = cals.find(_.primary).getOrElse(fail("no primary"))
      req = EventReq(
        cal.id,
        "書けない",
        "",
        "",
        false,
        "2026-12-01T01:00:00Z",
        "2026-12-01T02:00:00Z",
        "Asia/Tokyo",
        None,
        None,
        Nil,
        Nil,
        None
      )
      w <- bearer(at, Method.POST, "/api/events", Some(req.asJson))
      _ = assertEquals(w.status, Status.Forbidden)
      (m, isErr) <- mcp(
        at,
        "create_event",
        Json.obj("title" -> "書けない".asJson, "start" -> "2026-12-03T10:00".asJson, "end" -> "2026-12-03T11:00".asJson)
      )
      _ = assert(isErr && m.contains("参照のみ"), m)
      (l, lErr) <- mcp(at, "list_calendars", Json.obj())
      _ = assert(!lErr, l)
      // 許可し直すと、前のトークンは失効する
      tok2 <- grant(a, "read write")
      at2 = tok2.hcursor.get[String]("access_token").getOrElse(fail(tok2.noSpaces))
      old <- bearer(at, Method.GET, "/api/me")
      _ = assertEquals(old.status, Status.Unauthorized)
      rv <- fixture()._2.run(Request[IO](Method.POST, uri"/oauth/revoke").withEntity(UrlForm("token" -> at2))
        .putHeaders(org.http4s.headers.Authorization(BasicCredentials("skakapo", "skakapo-test-secret-0123456789"))))
      _ = assertEquals(rv.status, Status.Ok)
      gone <- bearer(at2, Method.GET, "/api/me")
      _ = assertEquals(gone.status, Status.Unauthorized)
    } yield ()
  }

  // ---------------------------------------------------------------- 外部のカレンダーの取り込み・購読

  private def ics(events: (String, String, String)*): String =
    (List("BEGIN:VCALENDAR", "VERSION:2.0", "X-WR-CALNAME:外部の予定") ++ events.toList.flatMap((uid, title, day) =>
      List(
        "BEGIN:VEVENT",
        s"UID:$uid",
        s"DTSTART;TZID=Asia/Tokyo:${day}T100000",
        s"DTEND;TZID=Asia/Tokyo:${day}T110000",
        s"SUMMARY:$title",
        "END:VEVENT"
      )
    ) ++
      List("END:VCALENDAR")).mkString("\r\n")

  private def importIcs(token: String, cal: UUID, text: String): IO[Response[IO]] = {
    val (_, app, _) = fixture()
    app.run(Request[IO](Method.POST, Uri.unsafeFromString(s"/api/calendars/$cal/import"))
      .putHeaders(Cookie(RequestCookie("skuaka_session", token)), Header.Raw(CIString("X-Skuaka"), "1"))
      .withEntity(text)(using EntityEncoder.stringEncoder).withContentType(org.http4s.headers.`Content-Type`(
        MediaType.unsafeParse("text/calendar")
      )))
  }

  private def december(t: String): IO[List[OccurrenceDto]] =
    call(t, Method.GET, "/api/events?from=2026-12-01&to=2027-01-01&tz=Asia/Tokyo").flatMap(json[List[OccurrenceDto]])

  test("取り込み: iCalendar のファイルを取り込む. 取り込み直すと変わった予定だけを上書きし、重ならない") {
    for {
      t <- login("取込 一郎", "torikomi@example.com")
      cal <- call(t, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.find(_.primary).get)
      r1 <-
        importIcs(t, cal.id, ics(("i1", "歯医者", "20261205"), ("i2", "飲み会", "20261210"))).flatMap(json[ImportResultDto])
      _ = assertEquals((r1.created, r1.updated, r1.removed), (2, 0, 0))
      r2 <-
        importIcs(t, cal.id, ics(("i1", "歯医者", "20261205"), ("i2", "飲み会", "20261210"))).flatMap(json[ImportResultDto])
      _ = assertEquals((r2.created, r2.updated), (0, 0))
      r3 <- importIcs(t, cal.id, ics(("i1", "歯医者（変更）", "20261205"))).flatMap(json[ImportResultDto])
      _ = assertEquals((r3.created, r3.updated, r3.removed), (0, 1, 0))
      occ <- december(t)
      _ = assertEquals(
        occ.filter(_.calendarId == cal.id).map(o => (o.title, o.canEdit)).sorted,
        List(("歯医者（変更）", true), ("飲み会", true))
      )
      _ = assertEquals(occ.find(_.title == "飲み会").map(_.start), Some("2026-12-10T01:00:00Z"))
      bad <- importIcs(t, cal.id, "<html>not ics</html>")
      _ = assertEquals(bad.status, Status.BadRequest)
    } yield ()
  }

  test("購読: iCalendar の URL を購読すると、読み取りだけのカレンダーができる. 読み直すと元から消えた予定は消える") {
    val (_, _, xa) = fixture()
    icsBody.set(ics(("s1", "全社会議", "20261207"), ("s2", "研修", "20261214")))
    for {
      t <- login("購読 二郎", "koudoku@example.com")
      bad <- call(t, Method.POST, "/api/calendars/subscribe", Some(SubscribeReq("ftp://ics.test/cal.ics").asJson))
      _ = assertEquals(bad.status, Status.BadRequest)
      badCode <- errorCode(bad)
      _ = assertEquals(badCode, Some(ErrorCode.SubscriptionUrlInvalid.code))
      cal <- call(
        t,
        Method.POST,
        "/api/calendars/subscribe",
        Some(SubscribeReq("webcal://ics.test/moved.ics").asJson)
      ).flatMap(json[CalendarDto])
      _ = assertEquals(cal.name, "外部の予定")
      _ = assertEquals(cal.subscription.flatMap(_.url), Some("https://ics.test/….ics")) // 伏せて返す
      _ = assert(!cal.writable)
      occ <- december(t)
      mine = occ.filter(_.calendarId == cal.id)
      _ = assertEquals(mine.map(_.title).sorted, List("全社会議", "研修"))
      _ = assert(mine.forall(!_.canEdit), mine)
      // 読み取りだけ: 予定を入れられず、取り込んだ予定も変えられない. ファイルの取り込みもできない
      req = EventReq(
        cal.id,
        "入れられない",
        "",
        "",
        false,
        "2026-12-01T01:00:00Z",
        "2026-12-01T02:00:00Z",
        "Asia/Tokyo",
        None,
        None,
        Nil,
        Nil,
        None
      )
      add <- call(t, Method.POST, "/api/events", Some(req.asJson))
      _ = assertEquals(add.status, Status.Forbidden)
      upd <- call(t, Method.PUT, s"/api/events/${mine.head.eventId}", Some(req.copy(title = "変えられない").asJson))
      _ = assertEquals(upd.status, Status.Forbidden)
      imp <- importIcs(t, cal.id, ics(("x", "x", "20261201")))
      _ = assertEquals(imp.status, Status.BadRequest)
      // 元が変わったら読み直す
      _ = icsBody.set(ics(("s1", "全社会議（場所変更）", "20261207"), ("s3", "忘年会", "20261225")))
      re <- call(t, Method.POST, s"/api/calendars/${cal.id}/sync").flatMap(json[CalendarDto])
      _ = assertEquals(re.subscription.flatMap(_.error), None)
      occ2 <- december(t)
      _ = assertEquals(occ2.filter(_.calendarId == cal.id).map(_.title).sorted, List("全社会議（場所変更）", "忘年会"))
      // 読めなくなったら理由を返し、予定はそのまま
      _ = icsBody.set("not ics")
      ng <- call(t, Method.POST, s"/api/calendars/${cal.id}/sync")
      _ = assertEquals(ng.status, Status.BadGateway)
      ngCode <- errorCode(ng)
      _ = assertEquals(ngCode, Some(ErrorCode.SubscriptionIcsInvalid.code))
      cals <- call(t, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
      _ = assertEquals(
        cals.find(_.id == cal.id).flatMap(_.subscription).map(x => (x.error, x.errorCode)),
        Some((Some(ErrorCode.SubscriptionIcsInvalid.message), Some(ErrorCode.SubscriptionIcsInvalid.code)))
      )
      // 前の版が残した失敗（コードが無い）: 例外の文（接続先のホスト・IP を含み得る）は落とし、状態のコードは残す
      legacy = (e: String) =>
        sql"update calendar set source_error = $e, source_error_code = null where id = ${cal.id}".update.run.transact(
          xa
        ) *>
          call(t, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
            .map(_.find(_.id == cal.id).flatMap(_.subscription).map(x => (x.error, x.errorCode)))
      l1 <- legacy("読めませんでした（Connection refused: internal-host.example/10.0.0.5:443）")
      _ = assertEquals(l1, Some((Some("読めませんでした"), None)))
      l2 <- legacy("読めませんでした（500）")
      _ = assertEquals(l2, Some((Some("読めませんでした（500）"), None)))
      occ3 <- december(t)
      _ = assertEquals(occ3.count(_.calendarId == cal.id), 2)
    } yield ()
  }

  test("購読: 内部のアドレス（localhost・社内のネットワーク・メタデータ）は読みに行かない") {
    def blocked(ip: String) = !NetGuard.allowed(java.net.InetAddress.getByName(ip), NetGuard.Allow.PublicOnly)
    List(
      "127.0.0.1",
      "10.1.2.3",
      "172.16.0.1",
      "192.168.1.1",
      "169.254.169.254",
      "100.64.0.1",
      "0.0.0.0",
      "::1",
      "fd00::1",
      "fe80::1",
      "::ffff:10.0.0.1",
      "::10.0.0.1",
      "64:ff9b::a9fe:a9fe",
      "2002:7f00:1::1",
      // IPv4 を埋め込んだ IPv6 は、中が外のアドレスでも読みに行かない（sbirds.net.NetAddress の判定表）
      "64:ff9b::808:808",
      "2002:808:808::1"
    )
      .foreach(ip => assert(blocked(ip), ip))
    List("8.8.8.8", "142.250.196.110", "2001:4860:4860::8888").foreach(ip =>
      assert(!blocked(ip), ip)
    )
    NetGuard.check("http://localhost:8095/x.ics", NetGuard.Policy.publicOnly).map(r =>
      assertEquals(r.left.map(CalendarImporter.rejected(_).code), Left(skuaka.core.ErrorCode.SubscriptionUrlNotPublic))
    )
  }

  test("購読・通知先の宛先を断った理由は原因ごとのコード. 前の版の購読の失敗の文は、例外の文を落として出す") {
    import NetGuard.Rejected
    assertEquals(
      List(Rejected.Internal("10.0.0.5"), Rejected.Unresolvable("x.invalid"), Rejected.BadScheme).map(r =>
        (CalendarImporter.rejected(r).code, HookService.rejected(r).code)
      ),
      List(
        ErrorCode.SubscriptionUrlNotPublic -> ErrorCode.HookUrlNotPublic,
        ErrorCode.SubscriptionHostUnresolvable -> ErrorCode.HookHostUnresolvable,
        ErrorCode.SubscriptionUrlInvalid -> ErrorCode.HookUrlInvalid
      )
    )
    // 断った理由の文言に、宛先のホスト・IP を入れない
    assert(!CalendarImporter.rejected(Rejected.Internal("10.0.0.5")).message.contains("10.0.0.5"))
    assertEquals(CalendarImporter.legacyError("読めませんでした（java.net.ConnectException: 10.0.0.5:443）"), "読めませんでした")
    assertEquals(CalendarImporter.legacyError("読めませんでした（404）"), "読めませんでした（404）")
    assertEquals(CalendarImporter.legacyError("時間内に読めませんでした"), "時間内に読めませんでした")
  }

  test("会議室・備品: 管理者だけが登録できる. 重なる予約は 409 で予定も保存しない. 空き・予約の一覧. 繰り返しの回. 受付の停止と削除") {
    def ev(cal: UUID, title: String, s: String, e: String, rs: List[UUID], rec: Option[Recurrence] = None) =
      EventReq(cal, title, "", "", false, s, e, "Asia/Tokyo", None, rec, Nil, Nil, None, resources = Some(rs))
    for {
      admin <- login("総務", "soumu@example.com", "staff, skuaka-admins")
      a <- login("会議室 甲", "kou@example.com", "staff")
      b <- login("会議室 乙", "otsu@example.com")
      am <- call(admin, Method.GET, "/api/me").flatMap(json[MeDto])
      me <- call(a, Method.GET, "/api/me").flatMap(json[MeDto])
      _ = assert(am.admin && !me.admin)
      // 管理者でなければ登録できない. 入力は確かめる
      no <- call(a, Method.POST, "/api/resources", Some(ResourceReq(ResourceKind.Room, "第1会議室").asJson))
      _ = assertEquals(no.status, Status.Forbidden)
      bad <- call(admin, Method.POST, "/api/resources", Some(ResourceReq("car", "社用車").asJson))
      _ = assertEquals(bad.status, Status.BadRequest)
      room <- call(
        admin,
        Method.POST,
        "/api/resources",
        Some(ResourceReq(ResourceKind.Room, "第1会議室", location = "3階", capacity = Some(8)).asJson)
      )
        .flatMap(json[ResourceDto])
      pj <- call(admin, Method.POST, "/api/resources", Some(ResourceReq(ResourceKind.Equipment, "プロジェクター").asJson))
        .flatMap(json[ResourceDto])
      _ = assertEquals(room.label, "第1会議室（3階・8人）")
      list <- call(a, Method.GET, "/api/resources").flatMap(json[List[ResourceDto]])
      _ = assertEquals(list.map(_.name), List("第1会議室", "プロジェクター"))
      ca <- call(a, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.head)
      cb <- call(b, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]]).map(_.head)
      // 甲が 10:00〜11:00（日本時間）に第1会議室を押さえる
      e1 <- call(
        a,
        Method.POST,
        "/api/events",
        Some(ev(ca.id, "企画会議", "2031-03-03T01:00:00Z", "2031-03-03T02:00:00Z", List(room.id)).asJson)
      )
        .flatMap(json[EventDto])
      _ = assertEquals(e1.resources.map(_.id), List(room.id))
      // 乙が 10:30 から押さえようとすると 409. 予定も作られない
      clash <- call(
        b,
        Method.POST,
        "/api/events",
        Some(ev(cb.id, "面談", "2031-03-03T01:30:00Z", "2031-03-03T02:30:00Z", List(room.id)).asJson)
      )
      _ = assertEquals(clash.status, Status.Conflict)
      msg <- clash.bodyText.compile.string
      _ = assert(
        msg.contains("SKUAKA-6005") && msg.contains("第1会議室") && msg.contains("10:30〜11:30 に、会議室 甲 さんの予約と重なります"),
        msg
      )
      none <- call(b, Method.GET, "/api/events/search?q=%E9%9D%A2%E8%AB%87").flatMap(json[List[OccurrenceDto]])
      _ = assertEquals(none, Nil)
      // 終わりと始まりが同じなら重ならない
      e2 <- call(
        b,
        Method.POST,
        "/api/events",
        Some(ev(cb.id, "面談", "2031-03-03T02:00:00Z", "2031-03-03T03:00:00Z", List(room.id)).asJson)
      )
        .flatMap(json[EventDto])
      // 空き: 10:00〜11:00 は予約あり. 甲の予定を編集しているときは、その予定を除く
      busy <- call(
        a,
        Method.GET,
        "/api/resources/availability?start=2031-03-03T01:00:00Z&end=2031-03-03T02:00:00Z"
      ).flatMap(json[List[UUID]])
      _ = assertEquals(busy, List(room.id))
      free <- call(
        a,
        Method.GET,
        s"/api/resources/availability?start=2031-03-03T01:00:00Z&end=2031-03-03T02:00:00Z&exclude=${e1.id}"
      )
        .flatMap(json[List[UUID]])
      _ = assertEquals(free, Nil)
      // 予約の一覧: 乙からは甲の予定の題名は見えない（予約した人は見える）. 自分の予定は開ける
      bs <- call(
        b,
        Method.GET,
        "/api/resources/bookings?from=2031-03-03&to=2031-03-04&tz=Asia/Tokyo"
      ).flatMap(json[List[BookingDto]])
      _ = assertEquals(
        bs.map(x => (x.title, x.organizer.map(_.name), x.occurrence.isDefined)),
        List(
          (Bookings.HiddenTitle, Some("会議室 甲"), false),
          ("面談", Some("会議室 乙"), true)
        )
      )
      // 甲が予定を 11:30 へ動かすと、乙の予約と重なるので 409（会議室は今のまま押さえている）
      moved <- call(
        a,
        Method.PUT,
        s"/api/events/${e1.id}",
        Some(ev(ca.id, "企画会議", "2031-03-03T02:30:00Z", "2031-03-03T03:30:00Z", Nil).copy(
          resources = None,
          version = Some(e1.version)
        ).asJson)
      )
      _ = assertEquals(moved.status, Status.Conflict)
      // 毎週の予定でプロジェクターを押さえると、3回目に重なる1回だけの予約は断る. その回を除けば入る
      w <- call(
        a,
        Method.POST,
        "/api/events",
        Some(ev(
          ca.id,
          "週次",
          "2031-03-04T05:00:00Z",
          "2031-03-04T06:00:00Z",
          List(pj.id),
          Some(Recurrence(Recurrence.Weekly))
        ).asJson)
      )
        .flatMap(json[EventDto])
      third <- call(
        b,
        Method.POST,
        "/api/events",
        Some(ev(cb.id, "発表", "2031-03-18T05:30:00Z", "2031-03-18T06:30:00Z", List(pj.id)).asJson)
      )
      _ = assertEquals(third.status, Status.Conflict)
      _ <- call(a, Method.DELETE, s"/api/events/${w.id}?scope=this&occurrence=2031-03-18T05:00:00Z").map(r =>
        assertEquals(r.status, Status.NoContent)
      )
      ok <- call(
        b,
        Method.POST,
        "/api/events",
        Some(ev(cb.id, "発表", "2031-03-18T05:30:00Z", "2031-03-18T06:30:00Z", List(pj.id)).asJson)
      )
      _ = assertEquals(ok.status, Status.Created)
      // 受付を止めると新しく押さえられない. 押さえている予定はそのまま変えられる
      _ <- call(
        admin,
        Method.PUT,
        s"/api/resources/${room.id}",
        Some(ResourceReq(ResourceKind.Room, "第1会議室", active = false).asJson)
      )
        .flatMap(json[ResourceDto])
      stopped <- call(
        b,
        Method.POST,
        "/api/events",
        Some(ev(cb.id, "雑談", "2031-03-05T01:00:00Z", "2031-03-05T02:00:00Z", List(room.id)).asJson)
      )
      _ = assertEquals(stopped.status, Status.BadRequest)
      kept <- call(
        b,
        Method.PUT,
        s"/api/events/${e2.id}",
        Some(ev(cb.id, "面談（変更）", "2031-03-03T02:00:00Z", "2031-03-03T03:00:00Z", List(room.id)).copy(version =
          Some(e2.version)
        ).asJson)
      )
        .flatMap(json[EventDto])
      _ = assertEquals(kept.resources.map(_.id), List(room.id))
      active <- call(a, Method.GET, "/api/resources").flatMap(json[List[ResourceDto]])
      _ = assertEquals(active.map(_.name), List("プロジェクター"))
      // 消すと予約は外れ、予定は残る
      _ <- call(admin, Method.DELETE, s"/api/resources/${pj.id}").map(r => assertEquals(r.status, Status.NoContent))
      wAfter <- call(a, Method.GET, s"/api/events/${w.id}").flatMap(json[EventDto])
      _ = assertEquals(wAfter.resources, Nil)
    } yield ()
  }

  // ---------------------------------------------------------------- 仕上げで足した確かめ（権限・上限・壊れた入力）

  private def evAt(cal: UUID, title: String, rec: Option[Recurrence] = None) =
    EventReq(
      cal,
      title,
      "",
      "",
      false,
      "2026-12-04T01:00:00Z",
      "2026-12-04T02:00:00Z",
      "Asia/Tokyo",
      None,
      rec,
      Nil,
      Nil,
      None
    )

  private def primaryOf(t: String): IO[CalendarDto] =
    call(
      t,
      Method.GET,
      "/api/calendars"
    ).flatMap(json[List[CalendarDto]]).map(_.find(_.primary).getOrElse(fail("no primary")))

  private def meOf(t: String): IO[MeDto] = call(t, Method.GET, "/api/me").flatMap(json[MeDto])

  test("通知先: 共有から外した人・閲覧に下げた人が設定した通知先は止まり、積んであった分も送らない") {
    def calls = { val xs = stuiCalls.toArray.toList.map(_.toString); stuiCalls.clear(); xs }
    def flush = IO.sleep(300.millis) *> hookService.store.process(50)(hookService.send).void
    val url = Some(HookReq(HookKind.Url, "", "http://hooks.test/recv", HookEvent.all, true).asJson)
    for {
      a <- login("通知 持主", "owner@hookperm.example.com")
      b <- login("通知 共有", "shared@hookperm.example.com")
      bme <- meOf(b)
      cal <- primaryOf(a)
      members = s"/api/calendars/${cal.id}/members"
      hooksPath = s"/api/calendars/${cal.id}/hooks"
      _ <- call(
        a,
        Method.POST,
        members,
        Some(MemberReq(bme.id.toString, CalRole.Edit).asJson)
      ).flatMap(json[List[MemberDto]])
      hs <- call(b, Method.POST, hooksPath, url).flatMap(json[List[HookDto]])
      _ = assertEquals(hs.map(_.createdBy.map(_.name)), List(Some("通知 共有")))
      _ = calls
      _ <- call(a, Method.POST, "/api/events", Some(evAt(cal.id, "共有中の予定").asJson)).flatMap(json[EventDto])
      _ <- flush
      _ = assert(calls.exists(_.contains("共有中の予定")))
      // 閲覧に下げると、その人の通知先は止まる
      _ <- call(
        a,
        Method.POST,
        members,
        Some(MemberReq(bme.id.toString, CalRole.View).asJson)
      ).flatMap(json[List[MemberDto]])
      hs2 <- call(a, Method.GET, hooksPath).flatMap(json[List[HookDto]])
      _ = assert(hs2.forall(!_.enabled), hs2)
      _ <- call(a, Method.POST, "/api/events", Some(evAt(cal.id, "下げた後の予定").asJson)).flatMap(json[EventDto])
      _ <- flush
      _ = assert(!calls.exists(_.contains("下げた後の予定")))
      // 戻して送り直す設定にしても、積んだ後に外されたら送らない
      _ <- call(
        a,
        Method.POST,
        members,
        Some(MemberReq(bme.id.toString, CalRole.Edit).asJson)
      ).flatMap(json[List[MemberDto]])
      h = hs.head
      _ <- call(b, Method.PUT, s"/api/hooks/${h.id}", url).flatMap(json[List[HookDto]])
      _ <- call(a, Method.POST, "/api/events", Some(evAt(cal.id, "外す前に積んだ予定").asJson)).flatMap(json[EventDto])
      _ <- IO.sleep(300.millis)
      _ <- call(a, Method.DELETE, s"$members/${bme.id}").flatMap(json[List[MemberDto]])
      _ <- flush
      _ = assert(!calls.exists(_.contains("外す前に積んだ予定")))
      ds <- hookService.store.deliveries(h.id, 5)
      _ = assertEquals(ds.headOption.flatMap(_.error), Some(HookStore.NotAllowed))
    } yield ()
  }

  test("利用者の管理: 管理者が画面から無効にすると、セッション・API トークンが使えなくなる. API トークンでは管理の操作をできない") {
    val (_, _, xa) = fixture()
    for {
      admin <- login("管理 太郎", "kanri@disable.example.com", "skuaka-admins")
      c <- login("退職 花子", "taishoku@disable.example.com")
      ame <- meOf(admin)
      cme <- meOf(c)
      tok <- call(
        c,
        Method.POST,
        "/api/tokens",
        Some(ApiTokenReq("x", TokenScope.Write, None).asJson)
      ).flatMap(json[ApiTokenCreated])
      atok <- call(admin, Method.POST, "/api/tokens", Some(ApiTokenReq("y", TokenScope.Write, None).asJson))
        .flatMap(json[ApiTokenCreated])
      disable = (d: Boolean) => Some(UserDisabledReq(d).asJson)
      r0 <- call(c, Method.PUT, s"/api/admin/users/${cme.id}/disabled", disable(true))
      _ = assertEquals(r0.status, Status.Forbidden)
      // 管理者でも API トークンからは管理の操作（利用者・会議室の登録）をできない
      r1 <- bearer(atok.token, Method.PUT, s"/api/admin/users/${cme.id}/disabled", disable(true))
      _ = assertEquals(r1.status, Status.Forbidden)
      r2 <- bearer(atok.token, Method.POST, "/api/resources", Some(ResourceReq(ResourceKind.Room, "トークンの部屋").asJson))
      _ = assertEquals(r2.status, Status.Forbidden)
      self <- call(admin, Method.PUT, s"/api/admin/users/${ame.id}/disabled", disable(true))
      _ = assertEquals(self.status, Status.BadRequest)
      found <- call(admin, Method.GET, "/api/admin/users?q=disable.example.com").flatMap(json[List[AdminUserDto]])
      _ = assertEquals(found.map(_.name).sorted, List("管理 太郎", "退職 花子"))
      d <- call(admin, Method.PUT, s"/api/admin/users/${cme.id}/disabled", disable(true)).flatMap(json[AdminUserDto])
      _ = assert(d.disabled)
      s1 <- call(c, Method.GET, "/api/me")
      _ = assertEquals(s1.status, Status.Unauthorized)
      s2 <- bearer(tok.token, Method.GET, "/api/me")
      _ = assertEquals(s2.status, Status.Unauthorized)
      // 無効にした人は ID でも共有の相手にできない
      cal <- primaryOf(admin)
      sh <- call(
        admin,
        Method.POST,
        s"/api/calendars/${cal.id}/members",
        Some(MemberReq(cme.id.toString, CalRole.View).asJson)
      )
      _ = assertEquals(sh.status, Status.NotFound)
      // 戻しても、失効させたトークンは戻らない
      e <- call(admin, Method.PUT, s"/api/admin/users/${cme.id}/disabled", disable(false)).flatMap(json[AdminUserDto])
      _ = assert(!e.disabled)
      s3 <- bearer(tok.token, Method.GET, "/api/me")
      _ = assertEquals(s3.status, Status.Unauthorized)
      // API トークンは、持ち主が長くログインしていなければ使えない（IdP で外された人のトークンを止める）
      okBefore <- bearer(atok.token, Method.GET, "/api/me")
      _ = assertEquals(okBefore.status, Status.Ok)
      _ <-
        sql"update app_user set last_login_at = now() - interval '100 days' where id = ${ame.id}".update.run.transact(
          xa
        )
      old <- bearer(atok.token, Method.GET, "/api/me")
      _ = assertEquals(old.status, Status.Unauthorized)
      _ <- sql"update app_user set last_login_at = now() where id = ${ame.id}".update.run.transact(xa)
    } yield ()
  }

  test("購読: 壊れた iCalendar（大きすぎる DURATION・NUL 文字・範囲の外の日付）でも 500 にならず、読める予定は取り込む. 購読の数に上限がある") {
    val broken = List(
      "BEGIN:VCALENDAR",
      "BEGIN:VEVENT",
      "UID:big",
      "DTSTART;TZID=Asia/Tokyo:20261207T100000",
      "DURATION:P99999999999999999999W",
      "SUMMARY:あふれる",
      "END:VEVENT",
      "BEGIN:VEVENT",
      "UID:far",
      "DTSTART:99991207T100000Z",
      "SUMMARY:遠い未来",
      "END:VEVENT",
      "BEGIN:VEVENT",
      "UID:nul",
      "DTSTART;TZID=Asia/Tokyo:20261208T100000",
      "DTEND;TZID=Asia/Tokyo:20261208T110000",
      "SUMMARY:NUL\u0000入り",
      "END:VEVENT",
      "END:VCALENDAR"
    ).mkString("\r\n")
    icsBody.set(broken)
    for {
      t <- login("壊れ 購読", "broken@ics.example.com")
      cal <- call(t, Method.POST, "/api/calendars/subscribe", Some(SubscribeReq("https://ics.test/cal.ics").asJson))
        .flatMap(json[CalendarDto])
      occ <- december(t)
      _ = assertEquals(occ.filter(_.calendarId == cal.id).map(_.title), List("あふれる", "NUL入り"))
      re <- call(t, Method.POST, s"/api/calendars/${cal.id}/sync")
      _ = assertEquals(re.status, Status.Ok)
      // 1人が持てる購読の数
      _ = icsBody.set(ics(("u1", "上限", "20261207")))
      _ <- (2 to CalendarImporter.MaxSubscriptions).toList.traverse_(_ =>
        call(t, Method.POST, "/api/calendars/subscribe", Some(SubscribeReq("https://ics.test/cal.ics").asJson))
          .flatMap(json[CalendarDto])
      )
      over <- call(t, Method.POST, "/api/calendars/subscribe", Some(SubscribeReq("https://ics.test/cal.ics").asJson))
      _ = assertEquals(over.status, Status.Conflict)
    } yield ()
  }

  test("予定: 当たる日の無い繰り返し・読めない回の指定は断る（予定は消さない）. 範囲の外の日付も断る") {
    for {
      t <- login("繰返 確認", "rrule@check.example.com")
      cal <- primaryOf(t)
      never = Recurrence(Recurrence.Monthly, byMonthDay = List(30), byMonth = List(2))
      r0 <- call(t, Method.POST, "/api/events", Some(evAt(cal.id, "2月30日", Some(never)).asJson))
      _ = assertEquals(r0.status, Status.BadRequest)
      far <- call(
        t,
        Method.POST,
        "/api/events",
        Some(evAt(cal.id, "遠い").copy(start = "3000-01-01T00:00:00Z", end = "3000-01-01T01:00:00Z").asJson)
      )
      _ = assertEquals(far.status, Status.BadRequest)
      e <- call(t, Method.POST, "/api/events", Some(evAt(cal.id, "毎週", Some(Recurrence(Recurrence.Weekly))).asJson))
        .flatMap(json[EventDto])
      bad <- call(t, Method.DELETE, s"/api/events/${e.id}?scope=this&occurrence=garbage")
      _ = assertEquals(bad.status, Status.BadRequest)
      still <- call(t, Method.GET, s"/api/events/${e.id}")
      _ = assertEquals(still.status, Status.Ok)
      ok <- call(t, Method.DELETE, s"/api/events/${e.id}?scope=this&occurrence=2026-12-11T01:00:00Z")
      _ = assertEquals(ok.status, Status.NoContent)
    } yield ()
  }

  test("秘密の値: 参照のみのトークンには公開リンク・購読の URL・Webhook の鍵を返さない. iCalendar の配信は変わらなければ 304. ログアウトはほかのサイトから受けない") {
    val (_, app, _) = fixture()
    for {
      t <- login("秘密 守", "secret@keep.example.com")
      cal <- primaryOf(t)
      _ <- call(
        t,
        Method.POST,
        s"/api/calendars/${cal.id}/public",
        Some(PublicLinkReq(CalRole.View).asJson)
      ).flatMap(json[CalendarDto])
      _ <- call(
        t,
        Method.POST,
        s"/api/calendars/${cal.id}/hooks",
        Some(HookReq(HookKind.Url, "", "http://hooks.test/recv", HookEvent.all, true).asJson)
      )
        .flatMap(json[List[HookDto]])
      ro <- call(
        t,
        Method.POST,
        "/api/tokens",
        Some(ApiTokenReq("参照", TokenScope.Read, None).asJson)
      ).flatMap(json[ApiTokenCreated])
      viaRo <- bearer(ro.token, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
      _ = assertEquals(viaRo.find(_.id == cal.id).flatMap(_.publicLink), None)
      hooksRo <- bearer(ro.token, Method.GET, s"/api/calendars/${cal.id}/hooks").flatMap(json[List[HookDto]])
      _ = assertEquals(hooksRo.map(h => (h.url, h.secret)), List(("", "")))
      mine <- primaryOf(t)
      link = mine.publicLink.getOrElse(fail("no link"))
      path = link.icsUrl.drop(apiCfg.publicUrl.length)
      f1 <- app.run(Request[IO](Method.GET, Uri.unsafeFromString(path)))
      etag = f1.headers.get(CIString("ETag")).map(_.head.value).getOrElse(fail("no etag"))
      f2 <- app.run(Request[IO](
        Method.GET,
        Uri.unsafeFromString(path)
      ).putHeaders(Header.Raw(CIString("If-None-Match"), etag)))
      _ = assertEquals(f2.status, Status.NotModified)
      _ <- call(t, Method.POST, "/api/events", Some(evAt(cal.id, "足した").asJson)).flatMap(json[EventDto])
      f3 <- app.run(Request[IO](
        Method.GET,
        Uri.unsafeFromString(path)
      ).putHeaders(Header.Raw(CIString("If-None-Match"), etag)))
      _ = assertEquals(f3.status, Status.Ok)
      out <- app.run(Request[IO](Method.POST, uri"/auth/logout").putHeaders(Cookie(RequestCookie("skuaka_session", t))))
      _ = assertEquals(out.status, Status.Forbidden)
    } yield ()
  }

  /** 前の形（v1: AAD なし、鍵は SHA-256(salt + APP_SECRET)）の暗号文. */
  private def legacyV1(plain: String): String = {
    val key =
      java.security.MessageDigest.getInstance("SHA-256").digest(("skuaka-secret-box:" + appSecret).getBytes("UTF-8"))
    val iv = Array.fill[Byte](12)(7)
    val c = javax.crypto.Cipher.getInstance("AES/GCM/NoPadding")
    c.init(
      javax.crypto.Cipher.ENCRYPT_MODE,
      new javax.crypto.spec.SecretKeySpec(key, "AES"),
      new javax.crypto.spec.GCMParameterSpec(128, iv)
    )
    "v1:" + java.util.Base64.getEncoder.encodeToString(iv ++ c.doFinal(plain.getBytes("UTF-8")))
  }

  test("秘密の値の暗号化: DB に平文を残さない. 前の形（平文・v1）は起動のときに v2 に移す. 別の行の暗号文は開けない. 署名の鍵は作ったときだけ返す") {
    val (_, _, xa) = fixture()
    val hookStore = new HookStore(xa, secrets)
    val cals = new CalendarStore(xa, new UserStore(xa), secrets)
    def isV2(v: Option[String]) = v.exists(_.startsWith(box.currentPrefix))
    type Row = (Option[String], Option[String], Option[String], Option[String])
    def hookRow(id: UUID): IO[Row] =
      sql"select url, url_enc, secret, secret_enc from calendar_hook where id = $id".query[Row].unique.transact(xa)
    def calRow(id: UUID): IO[Row] =
      sql"select public_token, public_token_enc, source_url, source_url_enc from calendar where id = $id".query[
        Row
      ].unique
        .transact(xa)
    for {
      t <- login("暗号 化子", "enc@secret.example.com")
      me <- meOf(t)
      cal <- primaryOf(t)
      hooksPath = s"/api/calendars/${cal.id}/hooks"
      hs <- call(
        t,
        Method.POST,
        hooksPath,
        Some(HookReq(HookKind.Url, "", "http://hooks.test/enc", HookEvent.all, true).asJson)
      )
        .flatMap(json[List[HookDto]])
      h = hs.find(_.kind == HookKind.Url).getOrElse(fail("no hook"))
      hs2 <- call(
        t,
        Method.POST,
        hooksPath,
        Some(HookReq(HookKind.StuiHook, "", s"$stuiUrl/hooks/secret-token-1", HookEvent.all, true).asJson)
      ).flatMap(json[List[HookDto]])
      sh = hs2.find(_.kind == HookKind.StuiHook).getOrElse(fail("no stui hook"))
      _ = assertEquals(hs2.map(_.secret).filter(_.nonEmpty), Nil)
      pub <- call(t, Method.POST, s"/api/calendars/${cal.id}/public", Some(PublicLinkReq(CalRole.View).asJson))
        .flatMap(json[CalendarDto])
      token = pub.publicLink.getOrElse(fail("no link")).pageUrl.split("/p/").last
      _ = icsBody.set(ics(("enc1", "暗号", "20261207")))
      sub <- call(
        t,
        Method.POST,
        "/api/calendars/subscribe",
        Some(SubscribeReq("https://ics.test/cal.ics?key=abcd1234").asJson)
      ).flatMap(json[CalendarDto])
      // 購読の URL は伏せて返す
      _ = assertEquals(sub.subscription.flatMap(_.url), Some("https://ics.test/…1234"))
      // DB には暗号文（v2）だけ. 公開リンクの値はハッシュで持つ
      r1 <- hookRow(h.id)
      _ = assert(r1._1.isEmpty && isV2(r1._2) && r1._3.isEmpty && isV2(r1._4), r1)
      r2 <- hookRow(sh.id)
      _ = assert(r2._1.isEmpty && isV2(r2._2) && r2._3.isEmpty && r2._4.isEmpty, r2)
      c1 <- calRow(cal.id)
      _ = assert(c1._1.isEmpty && isV2(c1._2), c1)
      hash <- sql"select public_token_hash from calendar where id = ${cal.id}".query[Option[String]].unique.transact(xa)
      _ = assertEquals(hash, Some(SecretBox.hash(token)))
      c2 <- calRow(sub.id)
      _ = assert(c2._3.isEmpty && isV2(c2._4), c2)
      got <- hookStore.get(h.id)
      _ = assertEquals(got.map(g => (g.url, g.secret)), Some(("http://hooks.test/enc", h.secret)))
      gotSh <- hookStore.get(sh.id)
      _ = assertEquals(gotSh.map(_.url), Some(s"$stuiUrl/hooks/secret-token-1"))
      feed <- call("", Method.GET, s"/ics/$token.ics")
      _ = assertEquals(feed.status, Status.Ok)
      // 前の形: 平文の列と v1 の暗号文. 移す前も読める
      _ <-
        sql"""update calendar_hook set url = 'http://hooks.test/legacy', url_enc = null, secret = 'legacy-secret', secret_enc = null
                 where id = ${h.id}""".update.run.transact(xa)
      _ <- sql"""update calendar set public_token = 'legacy-token', public_token_hash = null, public_token_enc = null
                 where id = ${cal.id}""".update.run.transact(xa)
      _ <-
        sql"update calendar set source_url = 'https://ics.test/legacy.ics', source_url_enc = null where id = ${sub.id}"
          .update.run.transact(xa)
      _ <- sql"""insert into integration_token (user_id, provider, token_enc) values (${me.id}, 'skaka', ${legacyV1(
          "old-token"
        )})
                 on conflict (user_id, provider) do update set token_enc = excluded.token_enc""".update.run.transact(xa)
      before <- hookStore.get(h.id)
      _ = assertEquals(before.map(_.secret), Some("legacy-secret"))
      legacyFeed <- call("", Method.GET, "/ics/legacy-token.ics")
      _ = assertEquals(legacyFeed.status, Status.Ok)
      // 起動のときの処理: 平文を暗号化して移し、v1 を v2 に書き直す
      _ <- SecretJobs.run(xa, new JobLock(xa, "test-node"), box)
      r3 <- hookRow(h.id)
      _ = assert(r3._1.isEmpty && isV2(r3._2) && r3._3.isEmpty && isV2(r3._4), r3)
      c3 <- calRow(cal.id)
      _ = assert(c3._1.isEmpty && isV2(c3._2), c3)
      c4 <- calRow(sub.id)
      _ = assert(c4._3.isEmpty && isV2(c4._4), c4)
      after <- hookStore.get(h.id)
      _ = assertEquals(after.map(g => (g.url, g.secret)), Some(("http://hooks.test/legacy", "legacy-secret")))
      it <-
        sql"select token_enc from integration_token where user_id = ${me.id} and provider = 'skaka'".query[String].unique
          .transact(xa)
      _ = assertEquals(
        (
          isV2(Some(it)),
          box.decrypt(it, sbirds.links.LinkClient.tokenContext(me.id, "skaka"))
        ),
        (true, Some("old-token"))
      )
      moved <- call("", Method.GET, "/ics/legacy-token.ics")
      _ = assertEquals(moved.status, Status.Ok)
      mine <- primaryOf(t)
      _ = assert(mine.publicLink.exists(_.pageUrl.endsWith("/p/legacy-token")), mine)
      subs <- call(t, Method.GET, "/api/calendars").flatMap(json[List[CalendarDto]])
      _ = assertEquals(subs.find(_.id == sub.id).flatMap(_.subscription).flatMap(_.url), Some("https://ics.test/….ics"))
      // 別の行の暗号文を写しても開けない
      _ <-
        sql"update calendar_hook set url_enc = (select url_enc from calendar_hook where id = ${h.id}) where id = ${sh.id}"
          .update.run.transact(xa)
      copied <- hookStore.get(sh.id)
      _ = assertEquals(copied.map(_.url), Some(""))
      // 署名の秘密の値: 一覧では返さない. 作り直したときだけ返す（Webhook の通知先だけ）
      list <- call(t, Method.GET, hooksPath).flatMap(json[List[HookDto]])
      _ = assertEquals(list.map(x => (x.id, x.secret, x.hasSecret)).toSet, Set((h.id, "", true), (sh.id, "", false)))
      re <- call(t, Method.POST, s"/api/hooks/${h.id}/secret").flatMap(json[List[HookDto]])
      fresh = re.find(_.id == h.id).map(_.secret).getOrElse("")
      _ = assert(fresh.length >= 24 && fresh != "legacy-secret", re)
      stored <- hookStore.get(h.id)
      _ = assertEquals(stored.map(_.secret), Some(fresh))
      noSecret <- call(t, Method.POST, s"/api/hooks/${sh.id}/secret")
      _ = assertEquals(noSecret.status, Status.BadRequest)
      put <- call(
        t,
        Method.PUT,
        s"/api/hooks/${h.id}",
        Some(HookReq(HookKind.Url, "名前", "", HookEvent.all, true).asJson)
      ).flatMap(json[List[HookDto]])
      _ = assertEquals(put.map(_.secret).filter(_.nonEmpty), Nil)
      // 伏せた URL のまま保存しても、今の URL のまま
      _ <-
        sql"update calendar_hook set url_enc = ${secrets.seal("calendar_hook", "url_enc", sh.id)(s"$stuiUrl/hooks/secret-token-1")} where id = ${sh.id}"
          .update.run.transact(xa)
      _ <- call(
        t,
        Method.PUT,
        s"/api/hooks/${sh.id}",
        Some(HookReq(HookKind.StuiHook, "受信", sh.url, HookEvent.all, true).asJson)
      ).flatMap(json[List[HookDto]])
      kept <- hookStore.get(sh.id)
      _ = assertEquals(kept.map(_.url), Some(s"$stuiUrl/hooks/secret-token-1"))
    } yield ()
  }

  test("予定あり・なしのみの予定の詳細は、主催者をカレンダーの所有者にする（予定を入れた人を伏せる）") {
    for {
      a <- login("所有 一郎", "owner@busy.example.com")
      c <- login("代理 二郎", "proxy@busy.example.com")
      b <- login("同僚 三郎", "peer@busy.example.com")
      cme <- meOf(c)
      cal <- primaryOf(a)
      _ <-
        call(a, Method.POST, s"/api/calendars/${cal.id}/members", Some(MemberReq(cme.id.toString, CalRole.Edit).asJson))
          .flatMap(json[List[MemberDto]])
      e <- call(c, Method.POST, "/api/events", Some(evAt(cal.id, "代理で入れた").asJson)).flatMap(json[EventDto])
      _ = assertEquals(e.organizer.name, "代理 二郎")
      _ <- call(b, Method.POST, s"/api/team/calendars/${cal.id}").flatMap(json[CalendarDto])
      seen <- call(b, Method.GET, s"/api/events/${e.id}").flatMap(json[EventDto])
      _ = assert(seen.busy)
      _ = assertEquals(seen.organizer.name, "所有 一郎")
    } yield ()
  }

  // ---------------------------------------------------------------- IdP（sruru）で使えなくなった人を止める

  private def subOf(id: UUID): IO[String] =
    sql"select sub from app_user where id = $id".query[String].unique.transact(fixture()._3)

  private val toolsList = Some(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 1.asJson, "method" -> "tools/list".asJson))

  test("IdP で止めると、セッションが消え、API トークン・連携のトークン（refresh token も）・MCP を断る. 戻すとそのまま使え、ログインでも戻る") {
    val (_, _, xa) = fixture()
    val h = new IdpUserEvents(new UserStore(xa))
    for {
      admin <- login("管理 次郎", "kanri@idp.example.com", "skuaka-admins")
      c <- login("外す 三郎", "hazusu@idp.example.com")
      cme <- meOf(c)
      sub <- subOf(cme.id)
      tok <- call(c, Method.POST, "/api/tokens", Some(ApiTokenReq("x", TokenScope.Write, None).asJson))
        .flatMap(json[ApiTokenCreated])
      g <- grant(c, "read write")
      at = g.hcursor.get[String]("access_token").getOrElse(fail(g.noSpaces))
      rt = g.hcursor.get[String]("refresh_token").getOrElse(fail(g.noSpaces))
      _ <- h.revoked(sub, "access_removed")
      _ <- h.revoked(sub, "disabled") // 何度呼ばれても同じ（最初の時刻を残し、理由は新しいもの）
      row <- sql"select idp_revoked_at is not null, idp_revoked_reason from app_user where id = ${cme.id}"
        .query[(Boolean, Option[String])].unique.transact(xa)
      _ = assertEquals(row, (true, Some("disabled")))
      n <- sql"select count(*) from session where user_id = ${cme.id}".query[Long].unique.transact(xa)
      _ = assertEquals(n, 0L)
      s1 <- call(c, Method.GET, "/api/me")
      _ = assertEquals(s1.status, Status.Unauthorized)
      s2 <- bearer(tok.token, Method.GET, "/api/me")
      _ = assertEquals(s2.status, Status.Unauthorized)
      s3 <- bearer(at, Method.GET, "/api/me")
      _ = assertEquals(s3.status, Status.Unauthorized)
      s4 <- bearer(tok.token, Method.POST, "/mcp", toolsList)
      _ = assertEquals(s4.status, Status.Unauthorized)
      s5 <- tokenReq("grant_type" -> "refresh_token", "refresh_token" -> rt)()
      _ = assertEquals(s5.status, Status.BadRequest)
      // 共有の相手の候補にも出ない
      found <- call(admin, Method.GET, "/api/users?q=hazusu@idp.example.com").flatMap(json[List[UserBrief]])
      _ = assertEquals(found.map(_.id), Nil)
      // 管理画面で分かる
      list <- call(admin, Method.GET, "/api/admin/users?q=idp.example.com").flatMap(json[List[AdminUserDto]])
      _ = assertEquals(list.find(_.id == cme.id).map(u => (u.disabled, u.idpRevoked)), Some((false, true)))
      // 戻す: トークンは消していないので、そのまま使える
      _ <- h.restored(sub)
      _ <- h.restored(sub)
      r1 <- bearer(tok.token, Method.GET, "/api/me")
      _ = assertEquals(r1.status, Status.Ok)
      r2 <- bearer(at, Method.GET, "/api/me")
      _ = assertEquals(r2.status, Status.Ok)
      r3 <- tokenReq("grant_type" -> "refresh_token", "refresh_token" -> rt)()
      _ = assertEquals(r3.status, Status.Ok)
      // ログインできたら戻る
      _ <- h.revoked(sub, "consent_revoked")
      c2 <- login("外す 三郎", "hazusu@idp.example.com")
      r4 <- call(c2, Method.GET, "/api/me")
      _ = assertEquals(r4.status, Status.Ok)
      // 知らない sub は何もしない
      _ <- h.revoked(s"nobody-${UUID.randomUUID()}", "deleted")
      _ <- h.restored(s"nobody-${UUID.randomUUID()}")
    } yield ()
  }

  test("IdP で戻しても、管理者が無効にした人は無効のまま") {
    val (_, _, xa) = fixture()
    val users = new UserStore(xa)
    val h = new IdpUserEvents(users)
    for {
      c <- login("無効 四郎", "mukou@idp2.example.com")
      cme <- meOf(c)
      sub <- subOf(cme.id)
      _ <- users.setDisabled(cme.id, true)
      _ <- h.revoked(sub, "disabled")
      _ <- h.restored(sub)
      u <- users.find(cme.id)
      _ = assertEquals(u.map(x => (x.disabled, x.idpRevoked)), Some((true, false)))
      subs <- users.oidcSubs
      _ = assert(subs.contains(sub))
    } yield ()
  }

  test("/auth/user-events: 署名の合う知らせで止め・戻す. 偽の JWT は 401") {
    val (_, _, xa) = fixture()
    val h = new IdpUserEvents(new UserStore(xa))
    for {
      oidc <- FakeIdp.oidc
      app = sbirds.http.UserEventRoutes(oidc, h).orNotFound
      c <- login("知らせ 五郎", "shirase@idp3.example.com")
      cme <- meOf(c)
      sub <- subOf(cme.id)
      tok <- call(c, Method.POST, "/api/tokens", Some(ApiTokenReq("x", TokenScope.Write, None).asJson))
        .flatMap(json[ApiTokenCreated])
      fake <- app.run(FakeIdp.post(FakeIdp.revoked(sub, forged = true)))
      _ = assertEquals(fake.status, Status.Unauthorized)
      r0 <- bearer(tok.token, Method.GET, "/api/me")
      _ = assertEquals(r0.status, Status.Ok)
      ok <- app.run(FakeIdp.post(FakeIdp.revoked(sub, "deleted")))
      _ = assertEquals(ok.status, Status.NoContent)
      r1 <- bearer(tok.token, Method.GET, "/api/me")
      _ = assertEquals(r1.status, Status.Unauthorized)
      back <- app.run(FakeIdp.post(FakeIdp.updated(sub)))
      _ = assertEquals(back.status, Status.NoContent)
      r2 <- bearer(tok.token, Method.GET, "/api/me")
      _ = assertEquals(r2.status, Status.Ok)
    } yield ()
  }

  test("値の変更の知らせで、名前・メールアドレス・画像をログインを待たずに合わせる") {
    val xa = fixture()._3
    for {
      c <- login("改名 する人", "kaimei@idp4.example.com")
      sub <- meOf(c).flatMap(m => subOf(m.id))
      _ <- sbirds.testkit.IdpUpdatedCheck(xa, new IdpUserEvents(new UserStore(xa)), sub)
    } yield ()
  }
}
