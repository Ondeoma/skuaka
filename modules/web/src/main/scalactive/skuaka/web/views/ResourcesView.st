<script lang="scala">
import skuaka.web.*
import skuaka.shared.*
import skuaka.web.parts.*
import org.scalajs.dom

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

// 会議室・備品の予約の表（行が会議室・備品）. 日は横が時刻で、空いているところを押すかドラッグすると、その会議室・備品を押さえた予定を作る.
// 週・月は横が日付で、日付の欄を押すとその日の表へ移る. 日付はカレンダーと同じ Store.date（ミニカレンダーでも動かせる）.
// 表示する会議室・備品は絞り込める（このブラウザに保存）. 1件に絞ったときの週は、行が日付・横が時刻の表になり、日と同じように予約できる.
// 管理者は会議室・備品の登録・変更もここで行う
case class State(mode: RV[String] = RV(Prefs.get("resourceView", "day")),
                 kind: RV[String] = RV(""),
                 /** 表示する会議室・備品の id（空ならすべて） */
                 only: RV[List[String]] = RV(Prefs.get("resourceOnly", "").split(",").toList.filter(_.nonEmpty)),
                 pick: RV[Boolean] = RV(false),
                 sel: RV[Option[Sel]] = RV(None),
                 list: RV[List[ResourceDto]] = RV(Nil),
                 bookings: RV[List[BookingDto]] = RV(Nil),
                 loaded: RV[Boolean] = RV(false),
                 now: RV[Double] = RV(js.Date.now()),
                 editing: RV[Option[Option[ResourceDto]]] = RV(None),
                 body: ElementRef[dom.HTMLElement] = ElementRef())

def initState() = State()

/** 時刻の表の1行（その会議室・備品の、その日）. */
case class Lane(r: ResourceDto, d: String)

/** ドラッグで選んでいる範囲（min0 は押した位置、min は今の位置. どちらも15分の枠の始まり）. */
case class Sel(rid: java.util.UUID, d: String, min0: Int, min: Int, moved: Boolean)

/** 1時間の幅（px）と、行の名前の欄の幅. */
val HourPx = 56
val NameW = 200
val Snap = 15

def mounted(s: State): Unit = {
  pageTitle("会議室・備品")
  reload(s)
  watch(computed((Store.date.v, s.mode.v, Store.weekStart.v)))((_, _) => loadBookings(s))
  // 1件に絞って週の表が時刻の表に変わったら、朝の位置へ
  watch(timeline(s))((_, _) => scrollToMorning(s))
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

/** 時刻の表は朝8時あたりを、週・月の表は左の端を見せる. */
def scrollToMorning(s: State): Unit =
  dom.window.setTimeout(() => s.body.foreach(_.scrollLeft = if (timeline(s).v) 8 * HourPx else 0), 0)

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

/** 絞り込みで選んでいる会議室・備品のうち、今もあるもの（空ならすべてを出す）. */
def shown(s: State) = computed(s.only.v.filter(id => s.list.v.exists(_.id.toString == id)))

def rows(s: State) = computed {
  val ids = shown(s).v
  s.list.v.filter(r => (s.kind.v.isEmpty || r.kind == s.kind.v) && (ids.isEmpty || ids.contains(r.id.toString)))
}

/** 1件だけを出しているか（週の表を時刻の表にする）. */
def single(s: State) = computed(rows(s).v.size == 1)

/** 横が時刻の表か（日、または1件だけの週）. */
def timeline(s: State) = computed(s.mode.v == "day" || (s.mode.v == "week" && single(s).v))

/** 時刻の表の行: 日は会議室・備品ごと、1件だけの週は日付ごと. */
def lanes(s: State) = computed {
  if (s.mode.v == "day") rows(s).v.map(Lane(_, Store.date.v))
  else if (timeline(s).v) rows(s).v.take(1).flatMap(r => days(s).v.map(Lane(r, _)))
  else Nil
}
def laneKey(l: Lane): String = s"${l.r.id}/${l.d}"

// ---------------------------------------------------------------- 絞り込み

def setOnly(s: State, ids: List[String]): Unit = {
  s.only := ids
  Prefs.set("resourceOnly", ids.mkString(","))
}
def showAll(s: State): Unit = { setOnly(s, Nil); s.pick := false }
def onlyThis(s: State, r: ResourceDto): Unit = { setOnly(s, List(r.id.toString)); s.pick := false }
def isShown(s: State, r: ResourceDto) = shown(s).mapC(ids => ids.isEmpty || ids.contains(r.id.toString))

/** チェックを切り替える（すべてを出しているときに外したら、それ以外を選んだことにする. 全部を選んだら「すべて」に戻す）. */
def toggleShown(s: State, r: ResourceDto): Unit = {
  val all = s.list.v.map(_.id.toString)
  val cur = if (shown(s).v.isEmpty) all else shown(s).v
  val next = if (cur.contains(r.id.toString)) cur.filterNot(_ == r.id.toString) else cur :+ r.id.toString
  setOnly(s, if (next.isEmpty || all.forall(next.contains)) Nil else all.filter(next.contains))
}

def pickLabel(s: State) = shown(s).mapC {
  case Nil => "すべての会議室・備品"
  case List(id) => s.list.v.find(_.id.toString == id).fold("1件")(_.name)
  case ids => s"${ids.size}件を表示"
}
def pickClass(s: State) = shown(s).mapC(ids => if (ids.isEmpty) "pickb" else "pickb on")
def filtered(s: State) = shown(s).mapC(_.nonEmpty)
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


/** その会議室・備品の、その日にかかる予約. */
def onDay(s: State, r: ResourceDto, d: String) = computed(
  s.bookings.v.filter(b =>
    b.resourceId == r.id && Store.firstDay(b.allDay, b.start) <= d && Store.lastDay(b.allDay, b.start, b.end) >= d
  )
)

def barStyle(b: BookingDto, l: Lane): String = {
  val (a, e) = minutes(b, l.d)
  s"left: ${a * HourPx / 60.0}px; width: ${math.max(4.0, (e - a) * HourPx / 60.0 - 2)}px; background: ${l.r.color}"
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

// ---------------------------------------------------------------- 時刻の表のドラッグ

/** 行の中の横の位置の分（15分単位）. */
def minuteAt(el: dom.HTMLElement, clientX: Double): Int = {
  val x = clientX - el.getBoundingClientRect().left
  math.max(0, math.min(24 * 60 - Snap, (x / HourPx * 60 / Snap).toInt * Snap))
}

/** 選んだ範囲の始まりと終わりの分（終わりは選んだ15分の枠の終わり）. */
def selRange(x: Sel): (Int, Int) = (math.min(x.min0, x.min), math.max(x.min0, x.min) + Snap)

private var moveL: js.Function1[dom.PointerEvent, Unit] = null
private var upL: js.Function1[dom.PointerEvent, Unit] = null

/** 空いているところを押す: 離すまでの範囲を選ぶ. 動かさずに離したら、その時刻から1時間. */
def down(s: State, l: Lane, e: dom.Event): Unit = {
  val pe = e.asInstanceOf[dom.PointerEvent]
  if (pe.button == 0 && l.r.active) {
    pe.preventDefault()
    val el = pe.currentTarget.asInstanceOf[dom.HTMLElement]
    val m0 = minuteAt(el, pe.clientX)
    s.sel := Some(Sel(l.r.id, l.d, m0, m0, moved = false))
    moveL = (ev: dom.PointerEvent) =>
      s.sel.v.foreach { x =>
        val m = minuteAt(el, ev.clientX)
        if (m != x.min) s.sel := Some(x.copy(min = m, moved = true))
      }
    upL = (_: dom.PointerEvent) => {
      dom.window.removeEventListener("pointermove", moveL)
      dom.window.removeEventListener("pointerup", upL)
      finish(s, l.r)
    }
    dom.window.addEventListener("pointermove", moveL)
    dom.window.addEventListener("pointerup", upL)
  }
}

private def finish(s: State, r: ResourceDto): Unit = s.sel.v.foreach { x =>
  s.sel := None
  val (a, b) = if (x.moved) selRange(x) else (x.min0, math.min(24 * 60, x.min0 + 60))
  Store.create(x.d, a, b, resources = List(r))
}

def selStyle(s: State, l: Lane) = s.sel.mapC {
  case Some(x) if x.rid == l.r.id && x.d == l.d =>
    val (a, b) = selRange(x)
    s"display: block; left: ${a * HourPx / 60.0}px; width: ${(b - a) * HourPx / 60.0 - 2}px"
  case _ => "display: none"
}
def selText(s: State, l: Lane) = s.sel.mapC {
  case Some(x) if x.rid == l.r.id && x.d == l.d => { val (a, b) = selRange(x); s"${Cal.hm(a)} – ${Cal.hm(b)}" }
  case _ => ""
}

def nowStyle(s: State, d: String) = s.now.mapC { _ =>
  if (d != Cal.today()) "display: none"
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
/** 1件だけの週の、行の日付の欄. */
def laneDayClass(d: String): String = dayHeadClass(d).replace("dh", "name sticky ld")
def laneDayText(d: String): String = s"${Cal.month(d)}/${Cal.day(d)}（${dayWeek(d)}）" + Holidays.name(d).fold("")(h => s" $h")

def cellClass(d: String): String = if (d == Cal.today()) "cell2 cur" else "cell2"
def dayNum(d: String): String = Cal.day(d).toString
def dayWeek(d: String): String = Cal.WeekNames(Cal.dow(d))

def sub(r: ResourceDto): String =
  (List(ResourceKind.label(r.kind)) ++ List(r.location.trim).filter(_.nonEmpty) ++ r.capacity.map(c => s"${c}人") ++
    (if (r.active) Nil else List("受付停止"))).mkString("・")

def hint(s: State) = computed {
  if (timeline(s).v) "空いているところを押すか、ドラッグして時間を選ぶと、その会議室・備品を押さえた予定を作れます。予定の編集の画面でも選べます。"
  else
    "日付の欄を押すと、その日の時刻の表に移ります（そこから予定を作れます）。予約を押すと詳細を開きます。" +
      (if (s.mode.v == "week") "会議室・備品を1件に絞ると、週の表でも時間を選んで予約できます。" else "")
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
      <div class="pickw">
        <button :class="pickClass(s)" title="表示する会議室・備品を選ぶ" @click="s.pick := !s.pick.v">{{ pickLabel(s) }} ▾</button>
        <div v-if="s.pick.v" class="pop-back" @click="s.pick := false"></div>
        <div v-if="s.pick.v" class="pop">
          <button class="ghost small" @click="showAll(s)">すべて表示</button>
          <label v-for="r in s.list" :key="r.id" class="pk">
            <input type="checkbox" :checked="isShown(s, r)" @change="toggleShown(s, r)">
            <span class="dot" :style="colorStyle(r)"></span><span class="grow">{{ r.name }}</span>
            <button class="ghost small" title="これだけを表示" @click.prevent="onlyThis(s, r)">だけ</button>
          </label>
        </div>
      </div>
      <button v-if="filtered(s)" class="ghost small" title="絞り込みを解除" @click="showAll(s)">✕</button>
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
      <template v-if="timeline(s)">
        <div class="head">
          <div class="name sticky" :style="nameStyle">
            <template v-if="isWeek(s)"><span class="dot" :style="colorStyle(rows(s).v.head)"></span><b class="n">{{ rows(s).v.head.name }}</b></template>
          </div>
          <div class="track" :style="trackStyle">
            <div v-for="h in hours" class="hh" :style="hourStyle"><span>{{ Cal.hm(h * 60) }}</span></div>
          </div>
        </div>
        <div v-for="l in lanes(s)" :key="laneKey(l)" :class="rowClass(l.r)">
          <div v-if="isDay(s)" class="name sticky" :style="nameStyle">
            <span class="dot" :style="colorStyle(l.r)"></span>
            <div class="nm grow"><div class="n link" :title='s"「${l.r.name}」だけを表示" + (if (l.r.description.isEmpty) "" else "\n" + l.r.description)' @click="onlyThis(s, l.r)">{{ l.r.name }}</div><div class="muted small">{{ sub(l.r) }}</div></div>
            <button v-if="isAdmin" class="ghost small" title="編集" @click="s.editing := Some(Some(l.r))">⋮</button>
          </div>
          <div v-else :class="laneDayClass(l.d)" :style="nameStyle" title="この日の表を見る" @click="openDay(s, l.d)">{{ laneDayText(l.d) }}</div>
          <div class="track lane" :style="trackStyle" @pointerdown.self="down(s, l, event)">
            <div v-for="h in hours" class="cell" :style="hourStyle"></div>
            <div v-for="b in onDay(s, l.r, l.d)" :class='hiddenClass("bar", b)' :style="barStyle(b, l)" :title="barTip(b)" @click.stop="openBooking(b)">{{ barText(b) }}</div>
            <div class="sel" :style="selStyle(s, l)">{{ selText(s, l) }}</div>
            <div class="now" :style="nowStyle(s, l.d)"></div>
          </div>
        </div>
      </template>
      <div v-if="timeline(s).mapC(!_)" class="grid" :style="gridStyle(s)">
        <div class="gname sticky ghead"></div>
        <div v-for="d in days(s)" :key="d" :class="dayHeadClass(d)" @click="openDay(s, d)" title="この日の時刻の表を見る">
          <span class="dn">{{ dayNum(d) }}</span><span class="dw">{{ dayWeek(d) }}</span>
        </div>
        <div v-for="r in rows(s)" :key="r.id" class="gr">
          <div :class="gnameClass(r)">
            <span class="dot" :style="colorStyle(r)"></span>
            <div class="nm grow"><div class="n link" :title='s"「${r.name}」だけを表示" + (if (r.description.isEmpty) "" else "\n" + r.description)' @click="onlyThis(s, r)">{{ r.name }}</div><div class="muted small">{{ sub(r) }}</div></div>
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
.row.off, .gname.off { opacity: .8; }
.sticky { position: sticky; left: 0; z-index: 2; background: var(--surface); border-right: 1px solid var(--line); }
.name, .gname { display: flex; align-items: center; gap: .5rem; padding: .3rem .5rem; box-sizing: border-box; }
.nm { min-width: 0; }
.n { font-weight: 600; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.dot { width: 12px; height: 12px; border-radius: 3px; flex: none; }
.track { position: relative; display: flex; }
.hh { box-sizing: border-box; border-left: 1px solid var(--line); font-size: .66rem; color: var(--muted); padding: .2rem .25rem; }
.lane { min-height: 46px; cursor: copy; user-select: none; touch-action: pan-y; }
.sel { display: none; position: absolute; top: 4px; bottom: 4px; background: var(--accent); color: var(--on-accent); border-radius: 6px; font-size: .74rem;
  padding: 0 .4rem; line-height: 38px; white-space: nowrap; overflow: hidden; opacity: .85; pointer-events: none; z-index: 2; }
.n.link { cursor: pointer; }
.n.link:hover { text-decoration: underline; }
/* 1件だけの週: 行の日付 */
.ld { cursor: pointer; font-size: .85rem; font-weight: 600; }
.ld:hover { background: var(--hover); }
.ld.sun { color: #e06666; }
.ld.sat { color: #6fa8dc; }
.ld.cur { color: #1a73e8; }
/* 表示する会議室・備品の絞り込み */
.pickw { position: relative; }
.pickb { max-width: 16rem; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.pickb.on { border-color: var(--accent); color: var(--accent); }
.pop-back { position: fixed; inset: 0; z-index: 20; }
.pop { position: absolute; top: calc(100% + 4px); left: 0; z-index: 21; min-width: 16rem; max-height: 60vh; overflow: auto; background: var(--surface);
  border: 1px solid var(--line); border-radius: 10px; box-shadow: 0 8px 24px rgba(0,0,0,.18); padding: .4rem; display: flex; flex-direction: column; gap: 2px; }
.pop > .ghost { align-self: flex-start; }
.pk { display: flex; align-items: center; gap: .45rem; padding: .25rem .35rem; border-radius: 6px; cursor: pointer; font-size: .88rem; }
.pk:hover { background: var(--hover); }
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
