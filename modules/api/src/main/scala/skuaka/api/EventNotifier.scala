package skuaka.api

import cats.effect.*
import cats.syntax.all.*
import skuaka.core.*
import skuaka.db.*
import sbirds.observe.{Log, Metrics, Telemetry}
import sbirds.links.{StuiClient, StuiMessage}
import sbirds.push.{PushMessage, PushService}

import java.time.{Instant, LocalDate}
import java.util.UUID
import scala.concurrent.duration.*

/**
 * 予定の通知. プッシュ通知（PWA）と、stui と連携した人には stui のボット「skuaka」からの DM（個人の設定で止められる）:
 *  - 招待: 予定のゲストに加えられた人へ
 *  - リマインダー: 予定に付けた通知（何分前）の時刻に、カレンダーの所有者・共有された人・ゲストへ（欠席の人を除く）.
 *    カレンダーの通知先（hooks）にも積む.
 *    複数ノードで動いても、reminder_sent に先に印を付けたノードだけが送る
 */
final class EventNotifier(events: EventStore,
                          users: UserStore,
                          push: PushService,
                          stui: Option[StuiClient] = None,
                          hooks: Option[HookService] = None,
                          publicUrl: String = "") {

  /** stui の DM（裏で送る. 届かなくても、ほかの通知は止めない. 連携していない人には送らない）. */
  private def dm(uid: UUID, m: StuiMessage): IO[Unit] =
    stui.traverse_(s =>
      s.link.connected(uid).flatMap(IO.whenA(_)(s.notify(uid, m).flatMap {
        case (sbirds.db.OutboxResult.Retry(e), _) => Log.report(ErrorCode.StuiNotifyFailed, e)
        case _ => IO.unit
      })).handleErrorWith(e => Log.report(ErrorCode.StuiNotifyFailed, e.toString, e)).start.void
    )

  /** 招待した人へ知らせる（失敗しても予定の保存は止めない）. */
  def invited(by: User, id: UUID, guests: List[UUID]): IO[Unit] =
    IO.whenA(guests.nonEmpty) {
      Telemetry.span("event.invite", "event.id" -> id.toString)(events.get(id).flatMap(_.traverse_ { r =>
        users.findMany(guests).flatMap(_.filterNot(_.disabled).traverse_ { t =>
          val g = t.id
          val body = s"${r.title}\n${When.text(r.span, When.zone(t.timezone))}" +
            (if r.location.nonEmpty then s"\n${r.location}" else "")
          push.send(g, PushMessage(s"${by.name} さんから予定に招待されました", body, "/", Some(s"invite-$id"))) *>
            IO.whenA(t.chatInvites)(dm(
              g,
              StuiMessage(
                s"📅 ${r.title}",
                s"${StuiMessage.plain(by.name)} さんから予定に招待されました\n${When.range(r.span, When.zone(t.timezone))}" +
                  (if r.location.nonEmpty then s"\n📍 ${StuiMessage.plain(r.location)}" else ""),
                HookPayload.link(publicUrl, r, r.span)
              )
            ))
        })
      })).handleErrorWith(e => Log.report(ErrorCode.InvitePushFailed, e.toString, e))
    }

  /** リマインダーを送る裏の処理（30秒ごと. 起動より前の時刻の分は送らない）. */
  def reminderLoop: IO[Nothing] = {
    def go(last: Instant): IO[Nothing] =
      IO.sleep(30.seconds) *> IO.realTimeInstant.flatMap { now =>
        Telemetry.span("reminder.scan")(scan(last, now)).handleErrorWith(e =>
          Log.report(ErrorCode.ReminderScanFailed, e.toString, e)
        ) *> go(now)
      }
    IO.realTimeInstant.flatMap(go)
  }

  /**
   * (last, now] に通知の時刻が来た回を送る. 読むのは、次の通知の時刻（event.reminder_at）が来た予定と、
   * 保存し直してまだ計算していない予定だけ. 送った後に次の時刻を書く.
   */
  private[api] def scan(last: Instant, now: Instant): IO[Unit] =
    events.remindersDue(now).flatMap(_.traverse_ { r =>
      EventNotifier.due(r, last, now).traverse_((o, m) =>
        events.markReminder(r.id, o.key, m).ifM(remind(r, o, m), IO.unit)
      ) *> events.setReminderAt(r.id, r.version, EventNotifier.next(r, now))
    })

  private def remind(r: EventRow, o: Span, minutes: Int): IO[Unit] = {
    val when = When.until(minutes)
    // 画面を開いているときの通知（Store.reminders）と同じ tag にして、2つ出ないようにする
    val tag = s"${r.id}${o.key}-$minutes"
    events.reminderTargets(r.id, r.calendarId).flatMap(_.traverse_ {
      (uid, tz, chat) =>
        val zone = When.zone(tz)
        val body = s"${When.text(o, zone, Some(LocalDate.now(zone)))}〜$when" +
          (if r.location.nonEmpty then s"\n${r.location}" else "")
        push.send(uid, PushMessage(r.title, body, "/", Some(tag))) *>
          IO.whenA(chat)(dm(
            uid,
            StuiMessage(
              s"🔔 ${r.title}",
              When.range(o, zone) + When.until(minutes) +
                (if r.location.nonEmpty then s"\n📍 ${StuiMessage.plain(r.location)}" else ""),
              HookPayload.link(publicUrl, r, o)
            )
          ))
    }) *> hooks.traverse_(_.reminder(r, o, minutes)) *> Metrics.count("skuaka.reminders.sent")
  }
}

object EventNotifier {

  /** 次の通知の時刻を探す先（これより先に回がなければ、その時刻に探し直す）. */
  private val Horizon = java.time.Duration.ofDays(400)

  /** (last, now] に通知の時刻が来た回と、何分前の通知か. */
  def due(r: EventRow, last: Instant, now: Instant): List[(Span, Int)] =
    if r.reminders.isEmpty then Nil
    else
      for {
        o <- Expand.occurrences(
          r.span,
          r.zone,
          r.recurrence,
          r.exdates.toSet,
          last,
          now.plusSeconds(r.reminders.max * 60L + 1),
          r.zone
        )
        m <- r.reminders
        at = o.bounds(r.zone)._1.minusSeconds(m * 60L)
        if at.isAfter(last) && !at.isAfter(now)
      } yield (o, m)

  /** now より後の、次の通知の時刻（なければ None. 繰り返しで Horizon の先まで回がなければ、その時刻に探し直す）. */
  def next(r: EventRow, now: Instant): Option[Instant] =
    if r.reminders.isEmpty then None
    else {
      val to = now.plus(Horizon)
      val ats = Expand.occurrences(
        r.span,
        r.zone,
        r.recurrence,
        r.exdates.toSet,
        now,
        to.plusSeconds(r.reminders.max * 60L + 1),
        r.zone
      ).flatMap(o => r.reminders.map(m => o.bounds(r.zone)._1.minusSeconds(m * 60L))).filter(_.isAfter(now))
      ats.minOption.orElse(Option.when(r.recurrence.isDefined)(to))
    }
}
