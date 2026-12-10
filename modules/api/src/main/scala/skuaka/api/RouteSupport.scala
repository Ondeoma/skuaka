package skuaka.api

import cats.effect.*
import org.http4s.*
import org.http4s.headers.`WWW-Authenticate`
import sbirds.http.{Csrf, Errors, HttpParts, RouteHelpers}
import sbirds.shared.AppError
import skuaka.core.ErrorCode
import skuaka.db.*

/**
 * *Routes に共通の補助（エラー応答・認証）. 本文・クエリ・パスの UUID は sbirds.http.RouteHelpers.
 */
trait RouteSupport extends RouteHelpers {
  protected def sessions: SessionAuth

  protected def bodyInvalid: sbirds.shared.ErrorCode = ErrorCode.RequestBodyInvalid

  /** エラーの応答（コード付きでログに出る）. detail を省くとコードの既定の文言. */
  protected def err(code: ErrorCode, detail: String | Null = null): IO[Response[IO]] =
    Errors.respond(AppError(code, Option(detail)))

  /** 画面からの更新の要求に付けるヘッダー. 他のサイトのフォームからは付けられない（CORS の事前確認が要る）ので CSRF を防げる. */
  private val csrf = Csrf.Policy.headerOnly("X-Skuaka")

  private def readOnly(req: Request[IO]): Boolean = Set(Method.GET, Method.HEAD).contains(req.method)

  /**
   * ログインしていなければ 401.
   * Cookie のときは、GET 以外に X-Skuaka ヘッダーが必要. API トークン（Bearer）はブラウザが自動では付けないので CSRF の確認は要らないが、
   * 参照のみのトークンでは GET しかできない.
   */
  protected def authed(req: Request[IO])(f: User => IO[Response[IO]]): IO[Response[IO]] =
    authedBy(req)(p => f(p.user))

  /** authed と同じ. 誰が（API トークンか、参照のみか）も受け取る. */
  protected def authedBy(req: Request[IO])(f: Principal => IO[Response[IO]]): IO[Response[IO]] =
    principal(req)(p =>
      if p.canWrite || readOnly(req) then f(p) else err(ErrorCode.ApiTokenReadOnly)
    )

  /** 画面（Cookie のセッション）からだけ受け付ける操作（API トークンの管理など）. */
  protected def interactive(req: Request[IO])(f: User => IO[Response[IO]]): IO[Response[IO]] =
    principal(req)(p => if p.token.isEmpty then f(p.user) else err(ErrorCode.ApiTokenNotAllowed))

  /**
   * 管理者（ADMIN_GROUPS）だけの操作. 管理者かはログインのときに IdP のグループで決めるので、
   * 画面のセッション（最長 SESSION_DAYS）からだけ受け付ける（期限のない API トークンで、外された後も管理できないように）.
   */
  protected def admin(req: Request[IO], denied: ErrorCode = ErrorCode.AdminOnly)(f: User => IO[Response[IO]])
    : IO[Response[IO]] =
    interactive(req)(u => if u.admin then f(u) else err(denied))

  /**
   * カレンダーの権限を確かめてから処理する（見られなければ notFound、need に足りなければ denied）.
   * need を省くと、見られれば（予定あり・なしのみを含む）よい.
   */
  protected def withRole(calendars: CalendarStore, u: User, id: java.util.UUID, need: String, notFound: ErrorCode)(
    denied: ErrorCode)(f: CalendarRow => IO[Response[IO]]): IO[Response[IO]] =
    calendars.get(u.id, id).flatMap {
      case None => err(notFound)
      case Some(c) if skuaka.shared.CalRole.rank(c.role) < skuaka.shared.CalRole.rank(need) => err(denied)
      case Some(c) => f(c)
    }

  /** Cookie で送られた GET 以外の要求に X-Skuaka ヘッダーがなければ断る（ほかのサイトからの要求. ログアウトなど、ログインを問わない操作にも）. */
  protected def ownSite(req: Request[IO])(f: => IO[Response[IO]]): IO[Response[IO]] =
    if sessions.bearer(req).isEmpty && Csrf.foreign(req, csrf) then err(ErrorCode.CrossSiteRequest) else f

  private def principal(req: Request[IO])(f: Principal => IO[Response[IO]]): IO[Response[IO]] = {
    val bearer = sessions.bearer(req).isDefined
    ownSite(req)(
      sessions.fromRequest(req).flatMap {
        // 操作したユーザーを、トレース（スパンの属性）とこの中のログに載せる
        case Some(p) => sbirds.observe.Telemetry.withUser(p.user.id.toString, p.user.name)(f(p))
        case None if bearer =>
          err(ErrorCode.ApiTokenInvalid).map(_.putHeaders(`WWW-Authenticate`(Challenge("Bearer", "skuaka"))))
        case None => err(ErrorCode.NotLoggedIn)
      }
    )
  }

  /** 302（キャッシュさせない）. */
  override protected def redirect(to: String, cookie: Option[ResponseCookie] = None): IO[Response[IO]] =
    IO.pure(HttpParts.redirect(to, cookie, noStore = true))

  /** 表示のタイムゾーン（クエリの tz → 利用者の設定 → Asia/Tokyo）. */
  protected def viewZone(req: Request[IO], u: User): java.time.ZoneId =
    param(req, "tz").flatMap(skuaka.core.Time.zone).orElse(skuaka.core.Time.zone(u.timezone)).getOrElse(
      RouteSupport.DefaultZone
    )

  /** yyyy-MM-dd の日付. */
  protected def date(s: Option[String]): Option[java.time.LocalDate] =
    s.flatMap(x => scala.util.Try(java.time.LocalDate.parse(x)).toOption)

  /** 結果が Right なら f、Left なら 400. */
  protected def valid[A](e: Either[String, A])(f: A => IO[Response[IO]]): IO[Response[IO]] =
    e.fold(err(ErrorCode.InvalidInput, _), f)
}

object RouteSupport {

  /** 利用者の設定がないときの表示のタイムゾーン. */
  val DefaultZone: java.time.ZoneId = java.time.ZoneId.of("Asia/Tokyo")
}
