package skuaka.api

import skuaka.core.Span
import skuaka.db.EventRow
import skuaka.shared.Recurrence

import java.time.{Instant, ZoneId}
import java.util.UUID

/** リマインダーの時刻（EventNotifier.due・next）. 30秒ごとの確認は、次の時刻が来た予定だけを読む. */
class ReminderSpec extends munit.FunSuite {

  private val tokyo = ZoneId.of("Asia/Tokyo")
  private def row(start: String, rec: Option[Recurrence], reminders: List[Int]): EventRow = {
    val s = Instant.parse(start)
    EventRow.of(
      UUID.randomUUID(),
      UUID.randomUUID(),
      None,
      "会議",
      "",
      "",
      Span.Timed(s, s.plusSeconds(3600)),
      tokyo,
      None,
      rec.map(_.toRrule),
      Nil,
      reminders,
      1
    )
  }

  test("次の通知の時刻: 繰り返しでは次の回の通知、通知が過ぎた単発の予定は None") {
    val now = Instant.parse("2026-12-10T00:00:00Z")
    val weekly = row("2026-12-01T01:00:00Z", Some(Recurrence(Recurrence.Weekly)), List(10, 60))
    assertEquals(EventNotifier.next(weekly, now), Some(Instant.parse("2026-12-15T00:00:00Z")))
    val once = row("2026-12-01T01:00:00Z", None, List(10))
    assertEquals(EventNotifier.next(once, now), None)
    val soon = row("2026-12-10T00:30:00Z", None, List(10, 60))
    assertEquals(EventNotifier.next(soon, now), Some(Instant.parse("2026-12-10T00:20:00Z")))
    // 当たる回が先の先にしかない繰り返しは、探す先の時刻に探し直す
    val yearly = row("2020-02-29T01:00:00Z", Some(Recurrence(Recurrence.Yearly)), List(10))
    assertEquals(EventNotifier.next(yearly, now), Some(now.plus(java.time.Duration.ofDays(400))))
  }

  test("(last, now] に来た通知だけを送る") {
    val r = row("2026-12-10T01:00:00Z", None, List(10, 60))
    val due = EventNotifier.due(r, Instant.parse("2026-12-10T00:49:30Z"), Instant.parse("2026-12-10T00:50:00Z"))
    assertEquals(due.map(_._2), List(10))
    assertEquals(
      EventNotifier.due(r, Instant.parse("2026-12-10T00:50:00Z"), Instant.parse("2026-12-10T00:50:30Z")),
      Nil
    )
  }
}
