package skuaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skuaka.core.*
import skuaka.shared.*

import java.time.Instant
import java.util.UUID
import scala.util.control.NoStackTrace

/** 予約が重なった相手: 会議室・備品、相手の予定、重なった（保存しようとした予定の）回の始まりと終わり. */
final case class BookingConflict(resource: ResourceDto, other: EventRow, at: (Instant, Instant))

/** 予約がほかの予定と重なったので、保存をやめた（トランザクションを戻すための例外）. */
final case class BookingConflictError(conflicts: List[BookingConflict]) extends RuntimeException with NoStackTrace

/** 会議室・備品の予約の SQL（予定の保存と同じトランザクションで使う）. */
object ResourceSql {

  val cols: Fragment = fr"r.id, r.kind, r.name, r.description, r.location, r.capacity, r.color, r.active"

  private def slot(r: EventRow): Booking.Slot = Booking.Slot(r.span, r.zone, r.recurrence, r.exdates.toSet)

  /**
   * 予定 r の予約を書き（ids を省けば今のまま）、押さえたものがほかの予定と重ならないかを確かめる. 重なれば BookingConflictError.
   * 押さえたものの行をロックしてから読むので、同じものを同時に予約しても、後の方が先の予約を見て断られる.
   */
  def book(r: EventRow, ids: Option[List[UUID]]): ConnectionIO[Unit] =
    for {
      _ <- ids.traverse_(set(r.id, _))
      held <- sql"select resource_id from event_resource where event_id = ${r.id}".query[UUID].to[List]
      cs <- if held.isEmpty then List.empty[BookingConflict].pure[ConnectionIO] else conflicts(r, held)
      _ <- BookingConflictError(cs).raiseError[ConnectionIO, Unit].whenA(cs.nonEmpty)
    } yield ()

  private def set(eventId: UUID, ids: List[UUID]): ConnectionIO[Unit] = {
    val xs = ids.distinct.toArray
    sql"delete from event_resource where event_id = $eventId and not (resource_id = any($xs))".update.run *>
      sql"""insert into event_resource (event_id, resource_id)
            select $eventId, r.id from resource r where r.id = any($xs) on conflict do nothing""".update.run.void
  }

  private def conflicts(r: EventRow, held: List[UUID]): ConnectionIO[List[BookingConflict]] = {
    val ids = held.sorted.toArray
    val (rs, re) = EventRow.range(r.span, r.zone, r.recurrence)
    // 先にロックする（全部が過ぎた予定でも、順番をそろえるため）
    val lock = (fr"select" ++ cols ++ fr"from resource r where r.id = any($ids) order by r.id for update").query[
      ResourceDto
    ].to[List]
    lock.flatMap { res =>
      Booking.window(rs, re, Instant.now()) match {
        case None => List.empty[BookingConflict].pure[ConnectionIO]
        case Some((from, to)) =>
          (fr"select er.resource_id," ++ EventStore.cols ++
            fr"""from event_resource er join event e on e.id = er.event_id
                 where er.resource_id = any($ids) and e.id <> ${r.id} and""" ++ EventStore.overlaps("e", from, to))
            .query[(UUID, EventRow)].to[List].map(found =>
              found.flatMap((rid, o) =>
                for {
                  x <- res.find(_.id == rid)
                  at <- Booking.firstOverlap(slot(r), slot(o), from, to)
                } yield BookingConflict(x, o, at)
              ).sortBy(c => (c.at._1, c.resource.name))
            )
      }
    }
  }
}

/** 会議室・備品（登録は管理者）と、その予約の一覧. */
final class ResourceStore(xa: Transactor[IO]) extends TxStore(xa) {
  import ResourceSql.cols

  /** 一覧（会議室が先、名前の順）. all でなければ予約を受け付けているものだけ. */
  def list(all: Boolean): IO[List[ResourceDto]] =
    tx((fr"select" ++ cols ++ fr"from resource r" ++ (if all then Fragment.empty else fr"where r.active") ++
      fr"order by r.kind = 'equipment', r.name, r.id").query[ResourceDto].to[List])

  def get(id: UUID): IO[Option[ResourceDto]] =
    tx((fr"select" ++ cols ++ fr"from resource r where r.id = $id").query[ResourceDto].option)

  def find(ids: List[UUID]): IO[List[ResourceDto]] =
    if ids.isEmpty then IO.pure(Nil)
    else
      tx((fr"select" ++ cols ++ fr"from resource r where r.id = any(${ids.distinct.toArray})").query[
        ResourceDto
      ].to[List])

  def create(r: ResourceDto): IO[Unit] = tx(
    sql"""insert into resource (id, kind, name, description, location, capacity, color, active)
          values (${r.id}, ${r.kind}, ${r.name}, ${r.description}, ${r.location}, ${r.capacity}, ${r.color}, ${r.active})""".update.run.void
  )

  def update(r: ResourceDto): IO[Boolean] = tx(
    sql"""update resource set kind = ${r.kind}, name = ${r.name}, description = ${r.description}, location = ${r.location},
            capacity = ${r.capacity}, color = ${r.color}, active = ${r.active} where id = ${r.id}""".update.run.map(_ >
      0)
  )

  /** 消す（入っていた予約も外れる. 予定は残る）. */
  def delete(id: UUID): IO[Boolean] = tx(sql"delete from resource where id = $id".update.run.map(_ > 0))

  /** 予定が押さえた会議室・備品. */
  def forEvent(eventId: UUID): IO[List[ResourceDto]] = tx(
    (fr"select" ++ cols ++
      fr"from event_resource er join resource r on r.id = er.resource_id where er.event_id = $eventId" ++
      fr"order by r.kind = 'equipment', r.name").query[ResourceDto].to[List]
  )

  /** 予定が押さえた会議室・備品の ID. */
  def idsFor(eventId: UUID): IO[List[UUID]] =
    tx(sql"select resource_id from event_resource where event_id = $eventId".query[UUID].to[List])

  /** [from, to) に重なりうる予約（会議室・備品の ID と予定. 繰り返しの展開は呼び出し側で行う）. only で絞れる. */
  def bookings(from: Instant, to: Instant, only: Option[List[UUID]] = None): IO[List[(UUID, EventRow)]] = tx(
    (fr"select er.resource_id," ++ EventStore.cols ++
      fr"from event_resource er join event e on e.id = er.event_id where" ++ EventStore.overlaps("e", from, to) ++
      only.fold(Fragment.empty)(xs => fr"and er.resource_id = any(${xs.toArray})"))
      .query[(UUID, EventRow)].to[List]
  )
}
