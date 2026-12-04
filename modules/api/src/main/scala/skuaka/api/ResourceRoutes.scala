package skuaka.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skuaka.core.*
import skuaka.db.*
import skuaka.shared.*

import java.time.temporal.ChronoUnit
import java.time.{Instant, LocalDate, ZoneId}
import java.util.UUID
import scala.util.Try

/** 会議室・備品の一覧・登録（管理者）と、予約の一覧・空き. */
final class ResourceRoutes(resources: ResourceStore, events: EventStore, users: UserStore, val sessions: SessionAuth)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "resources" => getResources(req)
    case req @ POST -> Root / "api" / "resources" => postResources(req)
    case req @ GET -> Root / "api" / "resources" / "bookings" => getBookings(req)
    case req @ GET -> Root / "api" / "resources" / "availability" => getAvailability(req)
    case req @ PUT -> Root / "api" / "resources" / UuidVar(id) => putResource(req, id)
    case req @ DELETE -> Root / "api" / "resources" / UuidVar(id) => deleteResource(req, id)
  }

  // 一覧（予約を受け付けているもの. 管理者が all=true を付けると、止めたものも）
  private def getResources(req: Request[IO]): IO[Response[IO]] =
    authed(req)(u => resources.list(u.admin && param(req, "all").contains("true")).flatMap(Ok(_)))

  private def postResources(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ =>
      body[ResourceReq](req)(r =>
        valid(ResourceRoutes.check(UUID.randomUUID(), r)) { x =>
          resources.create(x) *> Created(x)
        }
      )
    )

  private def putResource(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(_ =>
      body[ResourceReq](req)(r =>
        valid(ResourceRoutes.check(id, r)) { x =>
          resources.update(x).ifM(Ok(x), err(ErrorCode.ResourceNotFound))
        }
      )
    )

  // 消す（入っていた予約は外れる. 予定は残る）. 使わなくなっただけなら、予約の受付を止める（active = false）方がよい
  private def deleteResource(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(_ => resources.delete(id).ifM(NoContent(), err(ErrorCode.ResourceNotFound)))

  // 予約の一覧（繰り返しは展開して1回ずつ）. from・to は表示のタイムゾーンでの日付（to は含まない. 31日まで）. resource で1つに絞れる
  private def getBookings(req: Request[IO]): IO[Response[IO]] =
    authed(req) { u =>
      val view = param(req, "tz").flatMap(Time.zone).orElse(Time.zone(u.timezone)).getOrElse(ZoneId.of("Asia/Tokyo"))
      val only = param(req, "resource").flatMap(x => Try(UUID.fromString(x)).toOption).map(List(_))
      (date(param(req, "from")), date(param(req, "to"))) match {
        case (Some(a), Some(b)) if b.isAfter(a) && ChronoUnit.DAYS.between(a, b) <= 31 =>
          val (from, to) = (a.atStartOfDay(view).toInstant, b.atStartOfDay(view).toInstant)
          bookings(u, from, to, view, only).flatMap(Ok(_))
        case _ => err(ErrorCode.EventRangeInvalid)
      }
    }

  // 空き: [start, end) にほかの予定が予約している会議室・備品の ID（exclude の予定は除く. 編集中の予定）
  private def getAvailability(req: Request[IO]): IO[Response[IO]] =
    authed(req) { _ =>
      val exclude = param(req, "exclude").flatMap(x => Try(UUID.fromString(x)).toOption)
      (param(req, "start").flatMap(Time.instant), param(req, "end").flatMap(Time.instant)) match {
        case (Some(s), Some(e)) if e.isAfter(s) && ChronoUnit.DAYS.between(s, e) <= 31 =>
          resources.bookings(s, e).map { bs =>
            bs.filterNot((_, r) => exclude.contains(r.id)).filter((_, r) =>
              Expand.occurrences(r.span, r.zone, r.recurrence, r.exdates.toSet, s, e, r.zone, limit = 1).nonEmpty
            ).map(_._1).distinct
          }.flatMap(Ok(_))
        case _ => err(ErrorCode.ResourceRangeInvalid)
      }
    }

  /** 予約を回に展開する. 予定を見られる人にだけ題名と1回分の予定を返す（見られなければ「予約あり」と予約した人）. */
  private def bookings(u: User,
                       from: Instant,
                       to: Instant,
                       view: ZoneId,
                       only: Option[List[UUID]]): IO[List[BookingDto]] =
    for {
      bs <- resources.bookings(from, to, only)
      ids = bs.map(_._2.id).distinct
      seen <- events.visibleMany(u.id, ids).map(_.map(v => v.row.id -> v).toMap)
      orgs <- users.briefsOf(bs.flatMap(_._2.organizerId))
    } yield bs.flatMap { (rid, r) =>
      Expand.occurrences(r.span, r.zone, r.recurrence, r.exdates.toSet, from, to, view).map { o =>
        val v = seen.get(r.id).filterNot(_.busy)
        BookingDto(
          rid,
          r.id,
          v.fold(Bookings.HiddenTitle)(_.row.title),
          r.allDay,
          o.startText,
          o.endText,
          r.organizerId.flatMap(orgs.get),
          v.map(EventRoutes.occurrence(_, o))
        )
      }
    }.sortBy(b => (b.start, b.end))

  /** 管理者だけ. */
  private def admin(req: Request[IO])(f: User => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(u => if u.admin then f(u) else err(ErrorCode.ResourceAdminOnly))

  private def date(s: Option[String]): Option[LocalDate] = s.flatMap(x => Try(LocalDate.parse(x)).toOption)
}

object ResourceRoutes {

  /** 入力を確かめる（名前は必須. 色を省くと種類ごとの既定の色）. */
  def check(id: UUID, r: ResourceReq): Either[String, ResourceDto] =
    for {
      kind <- Either.cond(ResourceKind.all.contains(r.kind), r.kind, "種類は room か equipment です")
      name <- Option(r.name.trim).filter(_.nonEmpty).toRight("名前を入れてください")
      _ <- Check.text(name, "名前", 100)
      desc <- Check.text(r.description, "説明", 2000)
      loc <- Check.text(r.location.trim, "置き場所", 200)
      cap <- Either.cond(r.capacity.forall(c => c > 0 && c <= 10000), r.capacity, "定員は1〜10000人です")
      color <- r.color.filter(_.nonEmpty).fold(Right(ResourceKind.defaultColor(kind)))(Check.color)
    } yield ResourceDto(id, kind, name, desc, loc, cap, color, r.active)
}
