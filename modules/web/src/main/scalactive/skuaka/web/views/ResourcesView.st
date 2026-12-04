<script lang="scala">
import skuaka.web.*
import skuaka.shared.*
import skuaka.web.parts.*
import org.scalajs.dom

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

// 会議室・備品の予約の表（行が会議室・備品）. 日は横が時刻で、空いているところを押すと、その会議室・備品を押さえた予定を作る.
// 週・月は横が日付で、日付の欄を押すとその日の表へ移る. 日付はカレンダーと同じ Store.date（ミニカレンダーでも動かせる）.
// 管理者は会議室・備品の登録・変更もここで行う
case class State(mode: RV[String] = RV(Prefs.get("resourceView", "day")),
                 kind: RV[String] = RV(""),
                 list: RV[List[ResourceDto]] = RV(Nil),
                 bookings: RV[List[BookingDto]] = RV(Nil),
                 loaded: RV[Boolean] = RV(false),
                 now: RV[Double] = RV(js.Date.now()),
                 editing: RV[Option[Option[ResourceDto]]] = RV(None),
                 body: ElementRef[dom.HTMLElement] = ElementRef())

def initState() = State()

/** 1時間の幅（px）と、行の名前の欄の幅. */
val HourPx = 56
val NameW = 200

def mounted(s: State): Unit = {
  pageTitle("会議室・備品")
  reload(s)
  watch(computed((Store.date.v, s.mode.v, Store.weekStart.v)))((_, _) => loadBookings(s))
  // 予定を保存・削除したら（カレンダーの予定が読み直される）、予約も読み直す
  watch(Store.occurrences)((_, _) => loadBookings(s))
  useVisiblePolling(60000)(loadBookings(s))
  useInterval(60000)(s.now := js.Date.now())
  ()
}

/** 会議室・備品の一覧（管理者は受付を止めたものも）と予約を読み直す. */
def reload(s: State): Unit = {
  Toasts.report(Api.resources(all = Store.isAdmin.v)) { rs =>
    val first = !s.loaded.v
    s.list := rs
    s.loaded := true
    // 最初は朝8時あたりを見せる（表は一覧を読んでから出る）
    if (first) scrollToMorning(s)
  }
  Store.loadResources().failed.foreach(_ => ())
  loadBookings(s)
}

/** 日の表は朝8時あたりを、週・月の表は左の端を見せる. */
def scrollToMorning(s: State): Unit =
  dom.window.setTimeout(() => s.body.foreach(_.scrollLeft = if (s.mode.v == "day") 8 * HourPx else 0), 0)

private var seq = 0

/** 表示している期間の日付（日は1日、週は7日、月はその月の日）. */
def daysOf(mode: String, d: String): List[String] = mode match {
  case "week" => Cal.range(Cal.weekStart(d, Store.weekStart.v), 7)
  case "month" => { val m = Cal.monthStart(d); Cal.range(m, Cal.diffDays(m, Cal.addMonths(m, 1))) }
  case _ => List(d)
}

def loadBookings(s: State): Unit = {
  seq += 1
  val mine = seq
  val ds = daysOf(s.mode.v, Store.date.v)
  Api.bookings(ds.head, Cal.addDays(ds.last, 1)).foreach(bs => if (mine == seq) s.bookings := bs)
}

val modes: List[(String, String)] = List("day" -> "日", "week" -> "週", "month" -> "月")
def modeClass(s: State, m: String) = s.mode.mapC(c => if (c == m) "seg active" else "seg")

def setMode(s: State, m: String): Unit = {
  s.mode := m
  Prefs.set("resourceView", m)
  scrollToMorning(s)
}

def step(s: State, n: Int): Unit = Store.date := (s.mode.v match {
  case "week" => Cal.addDays(Store.date.v, 7 * n)
  case "month" => Cal.addMonths(Store.date.v, n)
  case _ => Cal.addDays(Store.date.v, n)
})

def title(s: State) = computed {
  val d = Store.date.v
  s.mode.v match {
    case "week" =>
      val ds = daysOf("week", d)
      val (a, b) = (ds.head, ds.last)
      s"${Cal.year(a)}年${Cal.month(a)}月${Cal.day(a)}日 – " + (if (Cal.month(a) == Cal.month(b)) "" else s"${Cal.month(b)}月") +
        s"${Cal.day(b)}日"
    case "month" => s"${Cal.year(d)}年${Cal.month(d)}月"
    case _ => Cal.longLabel(d)
  }
}

def isDay(s: State) = s.mode.mapC(_ == "day")
def isWeek(s: State) = s.mode.mapC(_ == "week")
def isMonth(s: State) = s.mode.mapC(_ == "month")
def days(s: State) = computed(daysOf(s.mode.v, Store.date.v))

/** 日付の欄を押したら、その日の表へ. */
def openDay(s: State, d: String): Unit = {
  Store.date := d
  setMode(s, "day")
}

val kinds: List[(String, String)] = List("" -> "すべて", ResourceKind.Room -> "会議室", ResourceKind.Equipment -> "備品")
def kindClass(s: State, k: String) = s.kind.mapC(c => if (c == k) "seg active" else "seg")

def rows(s: State) = computed(s.list.v.filter(r => s.kind.v.isEmpty || r.kind == s.kind.v))
def empty(s: State) = computed(s.loaded.v && rows(s).v.isEmpty)
def hours: List[Int] = (0 until 24).toList
def isAdmin = Store.isAdmin

/** その日の 0:00 からの分（日をまたぐ予約は、その日の分だけ）. */
def minutes(b: BookingDto, d: String): (Int, Int) =
  if (b.allDay) (0, 1440)
  else {
    val s = if (Cal.dateOf(b.start) < d) 0 else Cal.minutesOf(b.start)
    val e = if (Cal.dateOf(b.end) > d) 1440 else Cal.minutesOf(b.end)
    (s, math.max(e, s + 15))
  }

def barsOf(s: State, r: ResourceDto) = computed(s.bookings.v.filter(_.resourceId == r.id))

/** その会議室・備品の、その日にかかる予約. */
def onDay(s: State, r: ResourceDto, d: String) = computed(
  s.bookings.v.filter(b =>
    b.resourceId == r.id && Store.firstDay(b.allDay, b.start) <= d && Store.lastDay(b.allDay, b.start, b.end) >= d
  )
)

def barStyle(b: BookingDto, r: ResourceDto): String = {
  val (a, e) = minutes(b, Store.date.v)
  s"left: ${a * HourPx / 60.0}px; width: ${math.max(4.0, (e - a) * HourPx / 60.0 - 2)}px; background: ${r.color}"
}

/** 見られない予定（題名を伏せた予約）は斜線で出し、押しても開かない. */
def hiddenClass(base: String, b: BookingDto): String = if (b.occurrence.isDefined) base else s"$base hidden"

def barText(b: BookingDto): String =
  (if (b.allDay) "終日 " else s"${Cal.time(b.start)} ") + b.title + b.organizer.fold("")(o => s"（${o.name}）")

def timeText(b: BookingDto): String = if (b.allDay) "終日" else s"${Cal.time(b.start)} – ${Cal.time(b.end)}"

def barTip(b: BookingDto): String =
  s"${timeText(b)}　${b.title}" + b.organizer.fold("")(o => s"\n予約した人: ${o.name}")

/** 週の欄の時刻（前の日から続く予約は「〜終わり」. その日を通して続くなら「終日」）. */
def chipTime(b: BookingDto, d: String): String =
  if (b.allDay) "終日"
  else if (Cal.dateOf(b.start) < d) (if (Store.lastDay(false, b.start, b.end) > d) "終日" else s"〜${Cal.time(b.end)}")
  else Cal.time(b.start)

/** 月の欄は3件まで印を出し、残りは件数. */
val MonthMax = 3
def firstOf(s: State, r: ResourceDto, d: String) = onDay(s, r, d).mapC(_.take(MonthMax))
def moreOf(s: State, r: ResourceDto, d: String) = onDay(s, r, d).mapC(bs => if (bs.size > MonthMax) s"+${bs.size - MonthMax}" else "")
def cellTip(s: State, r: ResourceDto, d: String) =
  onDay(s, r, d).mapC(bs => (s"${Cal.label(d)}　${r.name}" :: bs.map(barTip(_).replace('\n', ' '))).mkString("\n"))

def openBooking(b: BookingDto): Unit = b.occurrence.foreach(o => Store.detail := Some(o))

/** 空いているところを押したら、その時刻（30分単位）から1時間、その会議室・備品を押さえた予定を作る. */
def createAt(r: ResourceDto, e: dom.Event): Unit = if (r.active) {
  val me = e.asInstanceOf[dom.MouseEvent]
  val el = e.currentTarget.asInstanceOf[dom.HTMLElement]
  val x = me.clientX - el.getBoundingClientRect().left
  val m = math.max(0, math.min(23 * 60 + 30, (x / HourPx * 60).toInt / 30 * 30))
  Store.create(Store.date.v, m, m + 60, resources = List(r))
}

def nowStyle(s: State) = s.now.mapC { _ =>
  if (Store.date.v != Cal.today()) "display: none"
  else s"left: ${Cal.minutesOf(new js.Date().toISOString()) * HourPx / 60.0}px"
}

def trackStyle: String = s"width: ${24 * HourPx}px"
def hourStyle: String = s"width: ${HourPx}px"
def nameStyle: String = s"width: ${NameW}px; min-width: ${NameW}px"
def colorStyle(r: ResourceDto): String = s"background: ${r.color}"
def rowClass(r: ResourceDto): String = if (r.active) "row" else "row off"
def gnameClass(r: ResourceDto): String = if (r.active) "gname sticky" else "gname sticky off"

/** 週・月の表の列（日付の数だけ等分. 月は狭くてもよい）. */
def gridStyle(s: State) = computed {
  val min = if (s.mode.v == "month") 34 else 110
  s"grid-template-columns: ${NameW}px repeat(${days(s).v.size}, minmax(${min}px, 1fr))"
}

def dayHeadClass(d: String): String = {
  val w = Cal.dow(d)
  (List("dh") ++ Option.when(d == Cal.today())("cur") ++ Option.when(w == 0 || Holidays.name(d).isDefined)("sun") ++
    Option.when(w == 6)("sat")).mkString(" ")
}
def cellClass(d: String): String = if (d == Cal.today()) "cell2 cur" else "cell2"
def dayNum(d: String): String = Cal.day(d).toString
def dayWeek(d: String): String = Cal.WeekNames(Cal.dow(d))

def sub(r: ResourceDto): String =
  (List(ResourceKind.label(r.kind)) ++ List(r.location.trim).filter(_.nonEmpty) ++ r.capacity.map(c => s"${c}人") ++
    (if (r.active) Nil else List("受付停止"))).mkString("・")

def hint(s: State) = s.mode.mapC {
  case "day" => "空いているところを押すと、その会議室・備品を押さえた予定を作れます。予定の編集の画面でも選べます。"
  case _ => "日付の欄を押すと、その日の時刻の表に移ります（そこから予定を作れます）。予約を押すと詳細を開きます。"
}

def saved(s: State): Unit = { s.editing := None; reload(s) }
</script>

<template>
  <div class="rv">
    <div class="bar-top">
      <button class="today" @click="Store.date := Cal.today()">今日</button>
      <button class="ghost round" title="前へ" @click="step(s, -1)">‹</button>
      <button class="ghost round" title="次へ" @click="step(s, 1)">›</button>
      <input type="date" v-model="Store.date" class="date">
      <h1 class="title">{{ title(s) }}</h1>
      <span class="grow"></span>
      <div class="segs">
        <button v-for="m in modes" :class="modeClass(s, m._1)" @click="setMode(s, m._1)">{{ m._2 }}</button>
      </div>
      <div class="segs">
        <button v-for="k in kinds" :class="kindClass(s, k._1)" @click="s.kind := k._1">{{ k._2 }}</button>
      </div>
      <button v-if="isAdmin" class="primary" @click="s.editing := Some(None)">＋ 会議室・備品を追加</button>
    </div>
    <p class="muted small hint">{{ hint(s) }}</p>
    <div v-if="empty(s)" class="empty">
      <p>会議室・備品はまだ登録されていません。</p>
      <p v-if="isAdmin" class="muted small">「＋ 会議室・備品を追加」から登録してください。</p>
      <p v-if="isAdmin.mapC(!_)" class="muted small">登録は管理者が行います。</p>
    </div>
    <div v-if="empty(s).mapC(!_)" class="board" ref="s.body">
      <template v-if="isDay(s)">
        <div class="head">
          <div class="name sticky" :style="nameStyle"></div>
          <div class="track" :style="trackStyle">
            <div v-for="h in hours" class="hh" :style="hourStyle"><span>{{ Cal.hm(h * 60) }}</span></div>
          </div>
        </div>
        <div v-for="r in rows(s)" :key="r.id" :class="rowClass(r)">
          <div class="name sticky" :style="nameStyle">
            <span class="dot" :style="colorStyle(r)"></span>
            <div class="nm grow"><div class="n" :title="r.description">{{ r.name }}</div><div class="muted small">{{ sub(r) }}</div></div>
            <button v-if="isAdmin" class="ghost small" title="編集" @click="s.editing := Some(Some(r))">⋮</button>
          </div>
          <div class="track lane" :style="trackStyle" @click.self="createAt(r, event)">
            <div v-for="h in hours" class="cell" :style="hourStyle"></div>
            <div v-for="b in barsOf(s, r)" :class='hiddenClass("bar", b)' :style="barStyle(b, r)" :title="barTip(b)" @click.stop="openBooking(b)">{{ barText(b) }}</div>
            <div class="now" :style="nowStyle(s)"></div>
          </div>
        </div>
      </template>
      <div v-if="isDay(s).mapC(!_)" class="grid" :style="gridStyle(s)">
        <div class="gname sticky ghead"></div>
        <div v-for="d in days(s)" :key="d" :class="dayHeadClass(d)" @click="openDay(s, d)" title="この日の時刻の表を見る">
          <span class="dn">{{ dayNum(d) }}</span><span class="dw">{{ dayWeek(d) }}</span>
        </div>
        <div v-for="r in rows(s)" :key="r.id" class="gr">
          <div :class="gnameClass(r)">
            <span class="dot" :style="colorStyle(r)"></span>
            <div class="nm grow"><div class="n" :title="r.description">{{ r.name }}</div><div class="muted small">{{ sub(r) }}</div></div>
            <button v-if="isAdmin" class="ghost small" title="編集" @click="s.editing := Some(Some(r))">⋮</button>
          </div>
          <div v-for="d in days(s)" :key="d" :class="cellClass(d)" :title="cellTip(s, r, d)" @click="openDay(s, d)">
            <template v-if="isWeek(s)">
              <div v-for="b in onDay(s, r, d)" :class='hiddenClass("chip", b)' :style="colorStyle(r)" @click.stop="openBooking(b)"><b>{{ chipTime(b, d) }}</b> {{ b.title }}</div>
            </template>
            <template v-if="isMonth(s)">
              <div v-for="b in firstOf(s, r, d)" :class='hiddenClass("tick", b)' :style="colorStyle(r)" @click.stop="openBooking(b)"></div>
              <div class="more muted">{{ moreOf(s, r, d) }}</div>
            </template>
          </div>
        </div>
      </div>
    </div>
  </div>
  <ResourceEditor v-for="e in s.editing.mapC(_.toList)" :key="e" :res="e" :onSaved="() => saved(s)" :onClose="() => s.editing := None" />
</template>

<style scoped>
.rv { display: flex; flex-direction: column; min-height: 0; flex: 1; padding: .6rem .8rem 1rem; }
.bar-top { display: flex; align-items: center; gap: .5rem; flex-wrap: wrap; }
.today { border-radius: 999px; padding: .35rem 1rem; }
.round { font-size: 1.4rem; line-height: 1; padding: .1rem .55rem; border-radius: 999px; }
.date { width: auto; }
.title { font-size: 1.2rem; font-weight: 500; margin: 0 0 0 .3rem; white-space: nowrap; }
.grow { flex: 1; }
.hint { margin: .5rem 0; }
.empty { text-align: center; padding: 3rem 1rem; }
.board { overflow: auto; border: 1px solid var(--line); border-radius: 10px; background: var(--surface); flex: 1; min-height: 0; position: relative; }
.head, .row { display: flex; width: max-content; }
.head { position: sticky; top: 0; z-index: 3; background: var(--surface); border-bottom: 1px solid var(--line); }
.row { border-bottom: 1px solid var(--line); }
.row.off, .gname.off { opacity: .55; }
.sticky { position: sticky; left: 0; z-index: 2; background: var(--surface); border-right: 1px solid var(--line); }
.name, .gname { display: flex; align-items: center; gap: .5rem; padding: .3rem .5rem; box-sizing: border-box; }
.nm { min-width: 0; }
.n { font-weight: 600; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.dot { width: 12px; height: 12px; border-radius: 3px; flex: none; }
.track { position: relative; display: flex; }
.hh { box-sizing: border-box; border-left: 1px solid var(--line); font-size: .66rem; color: var(--muted); padding: .2rem .25rem; }
.lane { min-height: 46px; cursor: copy; }
.row.off .lane { cursor: default; }
.cell { box-sizing: border-box; border-left: 1px solid var(--line); pointer-events: none; }
.bar { position: absolute; top: 6px; bottom: 6px; border-radius: 6px; color: #fff; font-size: .74rem; padding: 0 .4rem; line-height: 34px;
  white-space: nowrap; overflow: hidden; text-overflow: ellipsis; cursor: pointer; box-shadow: 0 1px 2px rgba(0,0,0,.2); }
.hidden { cursor: default; opacity: .7; background-image: repeating-linear-gradient(45deg, rgba(255,255,255,.18) 0 6px, transparent 6px 12px); }
.now { position: absolute; top: 0; bottom: 0; width: 2px; background: #ea4335; z-index: 1; pointer-events: none; }
/* 週・月: 行が会議室・備品、列が日付 */
.grid { display: grid; min-width: max-content; }
.gr { display: contents; }
.gname, .dh, .cell2 { border-bottom: 1px solid var(--line); }
.ghead, .dh { position: sticky; top: 0; z-index: 3; background: var(--surface); }
.ghead { z-index: 4; }
.dh { display: flex; flex-direction: column; align-items: center; padding: .25rem 0; border-left: 1px solid var(--line); cursor: pointer; font-size: .8rem; }
.dh:hover { background: var(--hover); }
.dh .dn { font-weight: 600; min-width: 1.7em; text-align: center; }
.dh .dw { font-size: .68rem; color: var(--muted); }
.dh.sun .dn, .dh.sun .dw { color: #e06666; }
.dh.sat .dn, .dh.sat .dw { color: #6fa8dc; }
.dh.cur .dn { background: #1a73e8; color: #fff; border-radius: 999px; }
.cell2 { border-left: 1px solid var(--line); padding: 3px; min-height: 46px; cursor: pointer; display: flex; flex-direction: column; gap: 2px; min-width: 0; }
.cell2:hover { background: var(--hover); }
.cell2.cur { background: rgba(26, 115, 232, .08); }
.chip { color: #fff; font-size: .7rem; border-radius: 4px; padding: 1px 4px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; cursor: pointer; }
.tick { height: 6px; border-radius: 3px; cursor: pointer; }
.more { font-size: .64rem; line-height: 1; }
@media (max-width: 720px) {
  .rv { padding: .4rem; }
  .title { font-size: 1rem; }
}
</style>
