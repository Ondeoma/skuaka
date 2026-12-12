package skuaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skuaka.shared.*

import java.time.Instant
import java.util.UUID

/**
 * 自分から見た予定（カレンダーの権限・招待への返事・ゲストの人数）.
 * busy は予定あり・なしだけ見える予定で、題名・説明・場所・色・通知・ゲストの人数を伏せてある（招待されていれば伏せない）.
 */
final case class VisibleEvent(row: EventRow, role: Option[String], response: Option[String], guests: Int) {
  def busy: Boolean = role.contains(CalRole.Busy) && response.isEmpty
}

object VisibleEvent {
  def of(row: EventRow, role: Option[String], response: Option[String], guests: Int): VisibleEvent = {
    val v = VisibleEvent(row, role, response, guests)
    if !v.busy then v
    else
      v.copy(
        row = row.copy(title = TeamAccess.BusyTitle, description = "", location = "", color = None, reminders = Nil),
        guests = 0
      )
  }
}

/** 取り込む予定の1行（EventStore.importSql の引数）. */
final case class ImportParams(id: UUID,
                              calendarId: UUID,
                              organizerId: Option[UUID],
                              title: String,
                              description: String,
                              location: String,
                              allDay: Boolean,
                              startAt: Option[Instant],
                              endAt: Option[Instant],
                              startDate: Option[java.time.LocalDate],
                              endDate: Option[java.time.LocalDate],
                              timezone: String,
                              rrule: Option[String],
                              exdates: Array[String],
                              rangeStart: Instant,
                              rangeEnd: Option[Instant],
                              sourceUid: String)

/** 予定の列と期間の条件（会議室・備品の予約でも使う）. */
object EventStore {

  /** 1つのカレンダーに入れられる予定の数（取り込みで際限なく増やさないように）. */
  val MaxEventsPerCalendar = 50000

  /**
   * 取り込んだ予定を書く文（元の UID ごとに、なければ作り、あれば変わったところだけ上書きする. 変わらなければ書かない＝数えない）.
   * 取り込みで作った予定には色・通知を付けない.
   */
  val importSql: String =
    """insert into event as e (id, calendar_id, organizer_id, title, description, location, all_day, start_at, end_at, start_date, end_date,
         timezone, rrule, exdates, range_start, range_end, source_uid)
       values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
       on conflict (calendar_id, source_uid) where source_uid is not null do update set
         title = excluded.title, description = excluded.description, location = excluded.location, all_day = excluded.all_day,
         start_at = excluded.start_at, end_at = excluded.end_at, start_date = excluded.start_date, end_date = excluded.end_date,
         timezone = excluded.timezone, rrule = excluded.rrule, exdates = excluded.exdates,
         range_start = excluded.range_start, range_end = excluded.range_end, version = e.version + 1, updated_at = now(),
         reminder_at = null
       where (e.title, e.description, e.location, e.all_day, e.start_at, e.end_at, e.start_date, e.end_date, e.timezone, e.rrule, e.exdates)
         is distinct from (excluded.title, excluded.description, excluded.location, excluded.all_day, excluded.start_at, excluded.end_at,
         excluded.start_date, excluded.end_date, excluded.timezone, excluded.rrule, excluded.exdates)"""

  /** EventRow の列（別名 e）. */
  val cols: Fragment =
    fr"""e.id, e.calendar_id, e.organizer_id, e.title, e.description, e.location, e.all_day, e.start_at, e.end_at,
                          e.start_date, e.end_date, e.timezone, e.color, e.rrule, e.exdates, e.reminders, e.version, e.updated_at"""

  /** [from, to) に重なりうる予定（別名 a. 繰り返しの展開は呼び出し側で行う. 終日の予定のタイムゾーンの差のため1日広く取る）. */
  def overlaps(a: String, from: Instant, to: Instant): Fragment =
    Fragment.const(s"$a.range_start <") ++ fr"${to.plusSeconds(86400)} and (" ++
      Fragment.const(s"$a.range_end is null or $a.range_end >") ++
      fr"${from.minusSeconds(86400)})"
}

/** 予定・ゲスト・会議室・備品の予約. */
final class EventStore(xa: Transactor[IO]) extends TxStore(xa) {

  import EventStore.{cols, overlaps}

  /**
   * 自分に見える予定（カレンダーのメンバーか、ゲスト）のうち cond（別名 x）に合うもの.
   * 2つの経路を union で先に絞るので、カレンダー・ゲストの索引が使える（OR の外部結合だと event 全体を読む）.
   * details なら、予定あり・なししか見えないカレンダーの予定を除く（題名などで探すとき）.
   */
  private def visible(uid: UUID,
                      cond: Fragment,
                      tail: Fragment = Fragment.empty,
                      details: Boolean = false): ConnectionIO[List[VisibleEvent]] = {
    val member = if details then fr"(cm.role <> 'team' or cc.team_access = 'view')" else Member.active("cc", "cm")
    (fr"select" ++ cols ++ fr"," ++ Member.eventRole("c", "m") ++
      fr""", a.response, (select count(*)::int from event_attendee g where g.event_id = e.id)
         from event e
         join calendar c on c.id = e.calendar_id
         left join calendar_member m on m.calendar_id = e.calendar_id and m.user_id = $uid
         left join event_attendee a on a.event_id = e.id and a.user_id = $uid
         where e.id in (
           select x.id from event x join calendar_member cm on cm.calendar_id = x.calendar_id and cm.user_id = $uid
             join calendar cc on cc.id = x.calendar_id where""" ++ member ++ fr"and" ++ cond ++
      fr"union select x.id from event x join event_attendee xa on xa.event_id = x.id and xa.user_id = $uid where" ++
      cond ++ fr")" ++ tail)
      .query[(EventRow, Option[String], Option[String], Int)].map(VisibleEvent.of).to[List]
  }

  def window(uid: UUID, from: Instant, to: Instant): IO[List[VisibleEvent]] = tx(visible(uid, overlaps("x", from, to)))

  /** 1つのカレンダーの [from, to) に重なりうる予定（公開リンクで見るとき）. */
  def calendarWindow(calendarId: UUID, from: Instant, to: Instant): IO[List[EventRow]] = tx((fr"select" ++ cols ++
    fr"from event e where e.calendar_id = $calendarId and" ++ overlaps("e", from, to)).query[EventRow].to[List])

  def visibleOne(uid: UUID, id: UUID): IO[Option[VisibleEvent]] = tx(visible(uid, fr"x.id = $id").map(_.headOption))

  /** ids のうち自分に見える予定. */
  def visibleMany(uid: UUID, ids: List[UUID]): IO[List[VisibleEvent]] =
    if ids.isEmpty then IO.pure(Nil) else tx(visible(uid, fr"x.id = any(${ids.distinct.toArray})"))

  /** タイトル・場所・説明で探す（新しい順）. */
  def search(uid: UUID, q: String, limit: Int): IO[List[VisibleEvent]] = tx {
    val like = Sql.like(q)
    visible(
      uid,
      fr"(x.title ilike $like or x.location ilike $like or x.description ilike $like)",
      fr"order by e.range_start desc limit $limit",
      details = true
    )
  }

  def get(id: UUID): IO[Option[EventRow]] =
    tx((fr"select" ++ cols ++ fr"from event e where e.id = $id").query[EventRow].option)

  def forCalendar(calendarId: UUID): IO[List[EventRow]] = tx((fr"select" ++ cols ++
    fr"from event e where e.calendar_id = $calendarId order by e.range_start").query[EventRow].to[List])

  /** カレンダーの予定の数と最後に変えた時刻（iCalendar の配信の ETag. 予定を足す・変える・消すと変わる）. */
  def feedVersion(calendarId: UUID): IO[(Int, Option[Instant])] =
    tx(sql"select count(*)::int, max(updated_at) from event where calendar_id = $calendarId".query[(
      Int,
      Option[Instant]
    )].unique)

  def attendees(id: UUID): IO[List[AttendeeDto]] = tx(
    (fr"select u.id, u.name, u.email," ++ UserCols.avatar("u") ++
      fr""", a.response from event_attendee a join app_user u on u.id = a.user_id
          where a.event_id = $id order by u.name""")
      .query[(UUID, String, Option[String], Option[String], String)].map((i, n, e, av, r) =>
        AttendeeDto(UserBrief(i, n, e, av), r)
      ).to[List]
  )

  private def rangeOf(r: EventRow): (Instant, Option[Instant]) = EventRow.range(r.span, r.zone, r.recurrence)

  /** ゲストを入れ替える（残る人の返事はそのまま. 存在しないユーザーの ID は入れない. 1文でまとめて入れる）. */
  private def setAttendees(id: UUID, users: List[UUID]): ConnectionIO[Unit] = {
    val us = users.distinct.toArray
    sql"delete from event_attendee where event_id = $id and not (user_id = any($us))".update.run *>
      (if us.isEmpty then ().pure[ConnectionIO]
       else
         sql"""insert into event_attendee (event_id, user_id)
               select $id, u.id from app_user u where u.id = any($us) on conflict do nothing""".update.run.void)
  }

  /**
   * 作る. resources は押さえる会議室・備品. 予約がほかの予定と重なれば BookingConflictError で失敗し、何も書かない
   * （以下の update・split も同じ. 書いた後に、押さえたものを行のロックで順に確かめるので、同時に保存しても二重に予約できない）.
   */
  def create(r: EventRow, attendees: List[UUID], resources: List[UUID] = Nil): IO[Unit] =
    tx(createC(r, attendees) *> ResourceSql.book(r, Some(resources)))

  /**
   * 変更する（version が違えば false. 別の人が先に変えた）. resources を省くと、押さえたものは今のまま（日時が変われば確かめ直す）.
   * recheck でなければ予約を確かめない（場所だけを書き足す・繰り返しを切って回を減らすときなど、重なりが増えない変更）.
   */
  def update(r: EventRow,
             attendees: Option[List[UUID]],
             expectedVersion: Option[Int],
             resources: Option[List[UUID]] = None,
             recheck: Boolean = true): IO[Boolean] =
    tx(updateC(r, attendees, expectedVersion).flatTap(ok => ResourceSql.book(r, resources).whenA(ok && recheck)))

  /** 繰り返しを切った元の予定を書き、切ったところからの新しい予定を作る（1つのトランザクションで）. */
  def split(cut: EventRow, next: EventRow, attendees: List[UUID], resources: List[UUID] = Nil): IO[Unit] =
    tx(updateC(cut, None, None) *> createC(next, attendees) *> ResourceSql.book(next, Some(resources)))

  private def createC(r: EventRow, attendees: List[UUID]): ConnectionIO[Unit] = {
    val (rs, re) = rangeOf(r)
    sql"""insert into event (id, calendar_id, organizer_id, title, description, location, all_day, start_at, end_at, start_date, end_date,
            timezone, color, rrule, exdates, reminders, range_start, range_end)
          values (${r.id}, ${r.calendarId}, ${r.organizerId}, ${r.title}, ${r.description}, ${r.location}, ${r.allDay}, ${r.startAt}, ${r.endAt},
            ${r.startDate}, ${r.endDate}, ${r.timezone}, ${r.color}, ${r.rrule}, ${r.exdates.toArray}, ${r.reminders.toArray}, $rs, $re)""".update.run *>
      setAttendees(r.id, attendees)
  }

  private def updateC(r: EventRow,
                      attendees: Option[List[UUID]],
                      expectedVersion: Option[Int]): ConnectionIO[Boolean] = {
    val (rs, re) = rangeOf(r)
    val check = expectedVersion.fold(Fragment.empty)(v => fr"and version = $v")
    (fr"""update event set calendar_id = ${r.calendarId}, title = ${r.title}, description = ${r.description}, location = ${r.location},
            all_day = ${r.allDay}, start_at = ${r.startAt}, end_at = ${r.endAt}, start_date = ${r.startDate}, end_date = ${r.endDate},
            timezone = ${r.timezone}, color = ${r.color}, rrule = ${r.rrule}, exdates = ${r.exdates.toArray}, reminders = ${r.reminders.toArray},
            range_start = $rs, range_end = $re, version = version + 1, updated_at = now(), reminder_at = null
          where id = ${r.id}""" ++ check).update.run.flatMap { n =>
      if n == 0 then false.pure[ConnectionIO] else attendees.traverse_(setAttendees(r.id, _)).as(true)
    }
  }

  def delete(id: UUID): IO[Unit] = tx(sql"delete from event where id = $id".update.run.void)

  /**
   * 取り込んだ予定を書く（元の UID ごとに、なければ作り、あれば変わったところだけ上書きする. 1つのトランザクションで）.
   * removeMissing なら、このカレンダーの取り込んだ予定のうち rows にないものを消す（購読で元から消えた予定）.
   * 取り込みで作った予定にはゲストを付けない. 戻り値は (作った数, 変えた数, 消した数).
   * 書いた後のカレンダーの予定の数が MaxEventsPerCalendar を超えるなら、何も書かずに None.
   */
  def importEvents(calendarId: UUID,
                   rows: List[(String, EventRow)],
                   removeMissing: Boolean): IO[Option[(Int, Int, Int)]] = tx {
    val uids = rows.map(_._1).toArray
    val params = rows.map { (uid, r) =>
      val (rs, re) = rangeOf(r)
      ImportParams(
        r.id,
        calendarId,
        r.organizerId,
        r.title,
        r.description,
        r.location,
        r.allDay,
        r.startAt,
        r.endAt,
        r.startDate,
        r.endDate,
        r.timezone,
        r.rrule,
        r.exdates.toArray,
        rs,
        re,
        uid
      )
    }
    val remove =
      if !removeMissing then 0.pure[ConnectionIO]
      else sql"""delete from event where calendar_id = $calendarId and source_uid is not null
                 and not (source_uid = any($uids))""".update.run
    // 前からある UID（作った数と変えた数を分けるため. 書くのはまとめて1回のバッチで）
    (
      sql"select source_uid from event where calendar_id = $calendarId and source_uid = any($uids)".query[
        String
      ].to[Set],
      sql"select count(*)::int from event where calendar_id = $calendarId".query[Int].unique
    ).tupled.flatMap { (existing, total) =>
      val created = rows.count(r => !existing.contains(r._1))
      if (if removeMissing then rows.size else total + created) > EventStore.MaxEventsPerCalendar then
        none[(Int, Int, Int)].pure[ConnectionIO]
      else
        for {
          written <- Update[ImportParams](EventStore.importSql).updateMany(params)
          n <- remove
        } yield Some((created, written - created, n))
    }
  }

  def rsvp(id: UUID, uid: UUID, response: String): IO[Boolean] =
    tx(sql"update event_attendee set response = $response where event_id = $id and user_id = $uid".update.run.map(_ >
      0))

  /** ゲストから外れる（招待された予定を自分のカレンダーから消す）. */
  def leave(id: UUID, uid: UUID): IO[Unit] =
    tx(sql"delete from event_attendee where event_id = $id and user_id = $uid".update.run.void)

  // ---------------------------------------------------------------- リマインダー（プッシュ通知）・メトリクス

  /** すべてのカレンダーの [from, to) に重なりうる予定. 繰り返しの展開は呼び出し側で行う. */
  def overlapping(from: Instant, to: Instant): IO[List[EventRow]] =
    tx((fr"select" ++ cols ++ fr"from event e where" ++ overlaps("e", from, to)).query[EventRow].to[List])

  /**
   * リマインダーの時刻が来たか、まだ次の時刻を計算していない（保存し直した）、通知の付いた時刻のある予定（索引 event_reminder_at_idx）.
   * 呼び出し側で送ってから setReminderAt で次の時刻を書く.
   */
  def remindersDue(now: Instant): IO[List[EventRow]] =
    tx((fr"select" ++ cols ++ fr"""from event e where not e.all_day and cardinality(e.reminders) > 0
          and (e.reminder_at is null or e.reminder_at <= $now)""").query[EventRow].to[List])

  /** 次のリマインダーの時刻を書く（None は次がない. 読んだ後に保存し直されていれば書かない. 保存で null に戻るので次に計算し直す）. */
  def setReminderAt(id: UUID, version: Int, at: Option[Instant]): IO[Unit] =
    tx(sql"""update event set reminder_at = coalesce($at, 'infinity'::timestamptz)
             where id = $id and version = $version""".update.run.void)

  /** カレンダーの予定の数（作る数の上限を確かめる）. */
  def count(calendarId: UUID): IO[Int] =
    tx(sql"select count(*)::int from event where calendar_id = $calendarId".query[Int].unique)

  /**
   * リマインダーを受け取る人（ユーザーの ID・タイムゾーン・stui の DM でも受け取るか）: カレンダーの所有者・共有された人（チームへの公開で加えた人は除く）と、
   * ゲスト. 欠席と返事した人・無効なユーザー（IdP で止めた人も）は除く.
   */
  def reminderTargets(id: UUID, calendarId: UUID): IO[List[(UUID, String, Boolean)]] = tx(
    sql"""select u.id, u.timezone, u.chat_reminders from app_user u
          where not u.disabled and u.idp_revoked_at is null and u.id in (
            select m.user_id from calendar_member m where m.calendar_id = $calendarId and m.role in ('owner', 'edit', 'view')
            union select a.user_id from event_attendee a where a.event_id = $id)
          and not exists (select 1 from event_attendee d where d.event_id = $id and d.user_id = u.id and d.response = 'declined')"""
      .query[(UUID, String, Boolean)].to[List]
  )

  /** リマインダーを送った印を付ける. 初めてなら true（ほかのノードが先に付けていれば false. 送らない）. */
  def markReminder(id: UUID, occurrence: String, minutes: Int): IO[Boolean] =
    tx(sql"insert into reminder_sent (event_id, occurrence, minutes) values ($id, $occurrence, $minutes) on conflict do nothing".update.run.map(
      _ > 0
    ))

  /** 古いリマインダーの送信の記録を消す（2日より前）. */
  def purgeReminders: IO[Unit] =
    tx(sql"delete from reminder_sent where sent_at < now() - interval '2 days'".update.run.void)
}
