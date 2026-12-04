package skuaka.core

import skuaka.shared.Recurrence

import java.time.temporal.ChronoUnit
import java.time.{Instant, ZoneId}

/** 会議室・備品の予約の重なり. 繰り返しの予定は回に展開して比べる（終日の予定は、その予定のタイムゾーンの0時から翌日の0時）. */
object Booking {

  /** 予約を比べる1つの予定（繰り返しの元の定義）. */
  final case class Slot(span: Span, zone: ZoneId, rule: Option[Recurrence], exdates: Set[String])

  /** 繰り返しの予定を、どこまで先まで確かめるか. */
  val HorizonDays = 730L

  /**
   * 重なりを確かめる期間. 過ぎた回は比べない（昨日から）. 終わりのない繰り返しは HorizonDays 日先まで.
   * 全部が過ぎた予定は None（確かめない. 昔の予定を直しても断らない）.
   */
  def window(rangeStart: Instant, rangeEnd: Option[Instant], now: Instant): Option[(Instant, Instant)] = {
    val from = Ordering[Instant].max(rangeStart, now.minus(1, ChronoUnit.DAYS))
    val limit = from.plus(HorizonDays, ChronoUnit.DAYS)
    val to = rangeEnd.fold(limit)(e => Ordering[Instant].min(e, limit))
    Option.when(to.isAfter(from))((from, to))
  }

  /** [from, to) にかかる回の、始まりと終わり（始まりの順）. */
  def intervals(s: Slot, from: Instant, to: Instant): List[(Instant, Instant)] =
    Expand.occurrences(s.span, s.zone, s.rule, s.exdates, from, to, s.zone, limit = 5000).map(_.bounds(s.zone))
      .sortBy(_._1)

  /** a と b が [from, to) の中で重なる最初の回（a の回）. 重ならなければ None. */
  def firstOverlap(a: Slot, b: Slot, from: Instant, to: Instant): Option[(Instant, Instant)] = {
    val xs = intervals(a, from, to).toVector
    val ys = intervals(b, from, to).toVector
    // 始まりの順に並んだ2つの列を同時にたどる（終わりが先に来る方を進める）
    @annotation.tailrec
    def go(i: Int, j: Int): Option[(Instant, Instant)] =
      if i >= xs.size || j >= ys.size then None
      else {
        val (x, y) = (xs(i), ys(j))
        if x._1.isBefore(y._2) && y._1.isBefore(x._2) then Some(x)
        else if x._2.isAfter(y._2) then go(i, j + 1)
        else go(i + 1, j)
      }
    go(0, 0)
  }
}
