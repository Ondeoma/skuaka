package skuaka.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.{Crypto, IdpDirectory}
import sbirds.http.Errors
import sbirds.shared.AppError
import skuaka.core.{ErrorCode, Ics, IcsEvent, Time}
import skuaka.db.*
import skuaka.shared.*

import java.time.Instant
import java.util.UUID

/** カレンダー・共有・表示の設定・iCalendar の配信. */
final class CalendarRoutes(calendars: CalendarStore,
                           events: EventStore,
                           users: UserStore,
                           val sessions: SessionAuth,
                           cfg: ApiConfig,
                           idp: IdpDirectory,
                           importer: Option[CalendarImporter] = None) extends RouteSupport {

  /**
   * iCalendar のファイルの取り込み（本文は iCalendar の文字列. 大きなファイルを受けるため、ほかの API と本文の上限を分ける）.
   * 予定を入れられるカレンダーにだけ取り込める. 同じファイルを取り込み直すと、変わった予定だけを上書きする.
   */
  val importRoutes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ POST -> Root / "api" / "calendars" / UuidVar(id) / "import" => postCalendarImport(req, id)
  }

  /** iCalendar のファイルの取り込みの要求か（本文の上限を分けるため）. */
  def isImport(req: Request[IO]): Boolean = req match {
    case POST -> Root / "api" / "calendars" / UuidVar(_) / "import" => true
    case _ => false
  }

  private def postCalendarImport(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Edit) {
      (p, c) =>
        val u = p.user
        if c.subscribed then err(ErrorCode.ImportIntoSubscribedCalendar)
        else
          withImporter { im =>
            // 本文はそのままの文字列（circe の EntityDecoder に取られないよう bodyText で読む. 文字コードの指定がなければ UTF-8）
            req.bodyText.compile.string.attempt.flatMap {
              // 本文が上限を超えた（sbirds.http.BodyLimit が CalendarRoutes.importTooLarge で止める）
              case Left(e: AppError) => Errors.respond(e)
              case Left(_) => err(ErrorCode.ImportFileUnreadable)
              case Right(text) =>
                val zone = Time.zone(u.timezone).getOrElse(java.time.ZoneOffset.UTC)
                im.importText(id, u.id, text, zone, removeMissing = false).flatMap {
                  case Left(e) => Errors.respond(e)
                  case Right((r, _)) => Ok(r)
                }
            }
          }
    }

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "calendars" => getCalendars(req)
    case req @ POST -> Root / "api" / "calendars" => postCalendars(req)
    case req @ POST -> Root / "api" / "calendars" / "subscribe" => postCalendarsSubscribe(req)
    case req @ POST -> Root / "api" / "calendars" / UuidVar(id) / "sync" => postCalendarSync(req, id)
    case req @ PUT -> Root / "api" / "calendars" / UuidVar(id) => putCalendar(req, id)
    case req @ PATCH -> Root / "api" / "calendars" / UuidVar(id) / "prefs" => patchCalendarPrefs(req, id)
    case req @ DELETE -> Root / "api" / "calendars" / UuidVar(id) => deleteCalendar(req, id)
    case req @ GET -> Root / "api" / "calendars" / UuidVar(id) / "members" => getCalendarMembers(req, id)
    case req @ POST -> Root / "api" / "calendars" / UuidVar(id) / "members" => postCalendarMembers(req, id)
    case req @ DELETE -> Root / "api" / "calendars" / UuidVar(id) / "members" / UuidVar(uid) =>
      deleteCalendarMember(req, id, uid)
    case req @ GET -> Root / "api" / "team" / "calendars" => getTeamCalendars(req)
    case req @ POST -> Root / "api" / "team" / "calendars" / UuidVar(id) => postTeamCalendar(req, id)
    case req @ POST -> Root / "api" / "calendars" / UuidVar(id) / "public" => postCalendarPublic(req, id)
    case req @ DELETE -> Root / "api" / "calendars" / UuidVar(id) / "public" => deleteCalendarPublic(req, id)
    case req @ GET -> Root / "ics" / file if file.endsWith(".ics") => getIcsFeed(req, file)
  }

  private def getCalendars(req: Request[IO]): IO[Response[IO]] =
    authedBy(req)(p => calendars.list(p.user.id).flatMap(dtos(p, _)).flatMap(Ok(_)))

  private def postCalendars(req: Request[IO]): IO[Response[IO]] =
    authedBy(req)(p =>
      body[CalendarReq](req)(r =>
        valid(checkReq(r))(ok => canOwnMore(p.user)(calendars.create(p.user.id, ok).flatMap(one(p, _))))
      )
    )

  // iCalendar の URL を購読する（読めたらカレンダーを作る. 予定は読み取りだけで、定期的に読み直す）
  private def postCalendarsSubscribe(req: Request[IO]): IO[Response[IO]] =
    authedBy(req)(p =>
      body[SubscribeReq](req)(r =>
        canOwnMore(p.user, subscribing = true)(
          withImporter(_.subscribe(p.user, r).flatMap(_.fold(e => Errors.respond(e), one(p, _))))
        )
      )
    )

  /** 1人が持てるカレンダー（CalendarStore.MaxOwned）・購読（CalendarImporter.MaxSubscriptions）の数より少なければ f. */
  private def canOwnMore(u: User, subscribing: Boolean = false)(f: => IO[Response[IO]]): IO[Response[IO]] =
    calendars.ownedCounts(u.id).flatMap {
      case (all, _) if all >= CalendarStore.MaxOwned =>
        err(ErrorCode.CalendarLimitReached, s"持てるカレンダーは1人 ${CalendarStore.MaxOwned} 個までです")
      case (_, subs) if subscribing && subs >= CalendarImporter.MaxSubscriptions =>
        err(ErrorCode.SubscriptionLimitReached, s"購読できるのは1人 ${CalendarImporter.MaxSubscriptions} 件までです")
      case _ => f
    }

  // 購読を今すぐ読み直す（所有者だけ. 前に読んでから少しの間は断る）
  private def postCalendarSync(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Owner) {
      (p, c) =>
        (c.sourceUrl, importer) match {
          case (Some(url), Some(im)) =>
            IO.realTimeInstant.flatMap { now =>
              if !im.canSyncNow(c, now) then err(ErrorCode.SubscriptionSyncTooSoon)
              else
                im.sync(Subscription(id, c.ownerId, url)).flatMap(_.fold(
                  e => Errors.respond(AppError(e.code, s"読み直せませんでした: ${e.message}")),
                  _ => one(p, id)
                ))
            }
          case _ => err(ErrorCode.CalendarNotSubscribed)
        }
    }

  private def putCalendar(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Owner)((p, _) =>
      body[CalendarReq](req)(r => valid(checkReq(r))(ok => calendars.update(id, ok) *> one(p, id)))
    )

  // 自分だけの表示の設定（色・表示するか）
  private def patchCalendarPrefs(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Busy) {
      (p, _) =>
        body[CalendarPrefReq](req) { r =>
          valid(r.color.filter(_.nonEmpty).traverse(Check.color))(_ =>
            calendars.setPrefs(p.user.id, id, r) *> one(p, id)
          )
        }
    }

  // 所有者は削除（予定もすべて消える）、ほかの人は共有から抜ける（チームに公開されたものは一覧から外す）
  private def deleteCalendar(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Busy) {
      (p, c) =>
        if c.role != CalRole.Owner then calendars.removeMember(id, p.user.id) *> NoContent()
        else if c.primary then err(ErrorCode.PrimaryCalendarNotDeletable)
        else calendars.delete(id) *> NoContent()
    }

  private def getCalendarMembers(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.View)((_, _) => calendars.members(id).flatMap(Ok(_)))

  private def postCalendarMembers(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Owner) {
      (p, _) =>
        body[MemberReq](req) { m =>
          if !Set(CalRole.View, CalRole.Edit).contains(m.role) then err(ErrorCode.ShareRoleInvalid)
          else
            resolve(m.user).flatMap {
              case None => err(ErrorCode.ShareUserNotFound)
              case Some(t) if t.id == p.user.id => err(ErrorCode.ShareWithSelf)
              case Some(t) => calendars.setMember(id, t.id, m.role) *> calendars.members(id).flatMap(Ok(_))
            }
        }
    }

  /** 共有の相手を決める. メールアドレスで見つからなければ、まだログインしたことのない IdP の利用者を先に登録してから探し直す. */
  private def resolve(s: String): IO[Option[User]] =
    users.resolve(s).flatMap {
      case None if s.contains('@') =>
        idp.preload(s.trim)(u => users.preRegister(u.sub, u.name, u.email)) *> users.resolve(s)
      case found => IO.pure(found)
    }

  private def deleteCalendarMember(req: Request[IO], id: UUID, uid: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Owner)((_, _) =>
      calendars.removeMember(id, uid) *> calendars.members(id).flatMap(Ok(_))
    )

  // チームの人が公開しているカレンダーを探す・自分の一覧に加える（外すのは DELETE /api/calendars/{id}）
  private def getTeamCalendars(req: Request[IO]): IO[Response[IO]] =
    authed(req)(u => calendars.team(u.id, param(req, "q").getOrElse(""), 200).flatMap(teamDtos).flatMap(Ok(_)))

  private def postTeamCalendar(req: Request[IO], id: UUID): IO[Response[IO]] =
    authedBy(req)(p => calendars.addTeam(p.user.id, id).ifM(one(p, id), err(ErrorCode.TeamCalendarNotFound)))

  // ログインしない人への公開リンク: 作る・範囲を変える（regenerate で作り直す. 前のリンクは使えなくなる）・やめる
  private def postCalendarPublic(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Owner) {
      (p, c) =>
        body[PublicLinkReq](req) { r =>
          if !Set(CalRole.Busy, CalRole.View).contains(r.access) then
            err(ErrorCode.PublishScopeInvalid)
          else {
            val token = Option.when(r.regenerate || c.publicToken.isEmpty)(Crypto.randomToken(24))
            calendars.setPublic(id, r.access, token) *> one(p, id)
          }
        }
    }

  private def deleteCalendarPublic(req: Request[IO], id: UUID): IO[Response[IO]] =
    withCalendar(req, id, CalRole.Owner)((p, _) => calendars.stopPublic(id) *> one(p, id))

  // iCalendar の配信（公開リンクを知っている人はだれでも読める. カレンダーアプリから URL で購読する）.
  // 予定が変わっていなければ（If-None-Match が ETag と同じなら）304 で返し、全予定を組み立て直さない
  private def getIcsFeed(req: Request[IO], file: String): IO[Response[IO]] =
    sbirds.observe.Telemetry.span("ics.feed")(calendars.byPublicToken(file.stripSuffix(".ics")).flatMap {
      case None => sbirds.observe.Metrics.count("skuaka.ics.requests", "result" -> "not_found") *>
          err(ErrorCode.IcsFeedNotFound)
      case Some(c) =>
        events.feedVersion(c.id).flatMap { (n, at) =>
          val etag = "\"" +
            Crypto.hex(Crypto.sha256(s"${c.id}|${c.name}|${c.access}|$n|${at.fold("")(_.toString)}")).take(32) + "\""
          val unchanged = req.headers.get(org.typelevel.ci.CIString("If-None-Match")).exists(_.head.value == etag)
          if unchanged then
            sbirds.observe.Metrics.count("skuaka.ics.requests", "result" -> "not_modified") *>
              IO.pure(Response[IO](Status.NotModified).putHeaders("ETag" -> etag, "Cache-Control" -> "no-cache"))
          else feed(c, etag)
        }
    })

  private def feed(c: PublicCalendarDto, etag: String): IO[Response[IO]] =
    events.forCalendar(c.id).flatMap { rows =>
      val evs = rows.map(VisibleEvent.of(_, Some(c.access), None, 0).row)
        .map(r =>
          IcsEvent(
            s"${r.id}@skuaka",
            r.title,
            r.description,
            r.location,
            r.span,
            r.zone,
            r.recurrence,
            r.exdates,
            r.updatedAt
          )
        )
      sbirds.observe.Metrics.count("skuaka.ics.requests", "result" -> "ok") *>
        IO.pure(sbirds.http.HttpParts.text(
          Status.Ok,
          Ics.calendar(c.name, evs, Instant.now()),
          MediaType.unsafeParse("text/calendar")
        )
          .putHeaders("Cache-Control" -> "no-cache", "ETag" -> etag))
    }

  private def link(r: CalendarRow): Option[PublicLinkDto] =
    r.publicToken.map(t => PublicLinkDto(s"${cfg.publicUrl}/p/$t", s"${cfg.publicUrl}/ics/$t.ics", r.publicAccess))

  /**
   * 秘密の値（公開リンク・購読の URL. Google カレンダーの非公開 URL などはそれ自体が鍵. 購読の URL は伏せる）は所有者にだけ、
   * 参照のみの API トークン・read の連携には返さない. 購読の失敗の理由も所有者にだけ返す.
   */
  private def dtos(p: Principal, rows: List[CalendarRow]): IO[List[CalendarDto]] =
    calendars.owners(rows.map(_.ownerId)).map { owners =>
      rows.map { r =>
        val owner = r.role == CalRole.Owner
        val secrets = owner && p.canWrite
        CalendarDto(
          r.id,
          r.name,
          r.description,
          r.color,
          r.myColor,
          r.visible,
          r.role,
          ownerBrief(owners, r.ownerId),
          r.primary,
          if secrets then link(r) else None,
          r.teamAccess,
          r.viaTeam,
          r.sourceUrl.map(url =>
            SubscriptionDto(
              Option.when(secrets && url.nonEmpty)(sbirds.auth.SecretBox.maskUrl(url)),
              r.syncedAt.map(_.toString),
              // コードの無い行（前の版が残したもの）は、接続先などを含み得る文を落とす
              (if r.syncErrorCode.isDefined then r.syncError else r.syncError.map(CalendarImporter.legacyError))
                .filter(_ => owner),
              r.syncErrorCode.filter(_ => owner)
            )
          )
        )
      }
    }

  private def ownerBrief(owners: Map[UUID, UserBrief], id: UUID): UserBrief =
    owners.getOrElse(id, UserBrief(id, "?", None, None))

  private def teamDtos(rows: List[TeamCalendarRow]): IO[List[TeamCalendarDto]] =
    calendars.owners(rows.map(_.ownerId)).map(owners =>
      rows.map(r =>
        TeamCalendarDto(
          r.id,
          r.name,
          r.description,
          r.color,
          ownerBrief(owners, r.ownerId),
          r.primary,
          r.access,
          r.added
        )
      )
    )

  /** カレンダーの権限を確かめてから処理する（見られなければ 404、足りなければ 403）. */
  private def withCalendar(req: Request[IO],
                           id: UUID,
                           need: String)(f: (Principal, CalendarRow) => IO[Response[IO]]): IO[Response[IO]] =
    authedBy(req)(p =>
      withRole(calendars, p.user, id, need, ErrorCode.CalendarNotFound)(
        if need == CalRole.Owner then ErrorCode.CalendarOwnerOnly else ErrorCode.CalendarNotEditable
      )(f(p, _))
    )

  private def checkReq(r: CalendarReq): Either[String, CalendarReq] =
    for {
      name <- Either.cond(r.name.trim.nonEmpty, r.name.trim, "名前を入力してください").flatMap(Check.text(_, "名前", 100))
      desc <- Check.text(r.description.trim, "説明", 2000)
      col <- Check.color(r.color)
      acc <- r.teamAccess.traverse(a => Either.cond(TeamAccess.all.contains(a), a, "チームへの公開の範囲が正しくありません"))
    } yield CalendarReq(name, col, desc, acc)

  private def one(p: Principal, id: UUID): IO[Response[IO]] =
    calendars.get(p.user.id, id).flatMap(_.traverse(r => dtos(p, List(r)).map(_.head))).flatMap {
      case Some(c) => Ok(c)
      case None => err(ErrorCode.CalendarNotFound)
    }

  /** 取り込み・購読ができないとき. */
  private def withImporter(f: CalendarImporter => IO[Response[IO]]): IO[Response[IO]] =
    importer.fold(err(ErrorCode.ImportNotAvailable))(f)

}

object CalendarRoutes {

  /** 取り込む iCalendar のファイルが大きすぎるときのエラー. */
  def importTooLarge: AppError =
    AppError(ErrorCode.ImportFileTooLarge, s"ファイルが大きすぎます（${IcsImport.MaxBytes / 1024 / 1024}MB まで）")
}
