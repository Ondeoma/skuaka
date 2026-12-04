<script lang="scala">
import skuaka.web.*
import skuaka.shared.*
import skuaka.web.parts.*
import org.scalajs.dom

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

// 会議室・備品の予約の表（1日分. 行が会議室・備品、横が時刻）. 空いているところを押すと、その会議室・備品を押さえた予定を作る.
// 管理者は会議室・備品の登録・変更もここで行う
case class State(date: RV[String] = RV(Store.date.v),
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
  watch(s.date)((_, _) => loadBookings(s))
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
    if (first) dom.window.setTimeout(() => s.body.foreach(_.scrollLeft = 8 * HourPx), 0)
  }
  Store.loadResources().failed.foreach(_ => ())
  loadBookings(s)
}

private var seq = 0

def loadBookings(s: State): Unit = {
  seq += 1
  val mine = seq
  Api.bookings(s.date.v, Cal.addDays(s.date.v, 1)).foreach(bs => if (mine == seq) s.bookings := bs)
}

def step(s: State, n: Int): Unit = s.date := Cal.addDays(s.date.v, n)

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

def barStyle(s: State, b: BookingDto, r: ResourceDto): String = {
  val (a, e) = minutes(b, s.date.v)
  s"left: ${a * HourPx / 60.0}px; width: ${math.max(4.0, (e - a) * HourPx / 60.0 - 2)}px; background: ${r.color}"
}

def barClass(b: BookingDto): String = if (b.occurrence.isDefined) "bar" else "bar hidden"

def barText(b: BookingDto): String =
  (if (b.allDay) "終日 " else s"${Cal.time(b.start)} ") + b.title + b.organizer.fold("")(o => s"（${o.name}）")

def barTip(b: BookingDto): String =
  (if (b.allDay) "終日" else s"${Cal.time(b.start)} – ${Cal.time(b.end)}") + s"　${b.title}" +
    b.organizer.fold("")(o => s"\n予約した人: ${o.name}")

def openBooking(b: BookingDto): Unit = b.occurrence.foreach(o => Store.detail := Some(o))

/** 空いているところを押したら、その時刻（30分単位）から1時間、その会議室・備品を押さえた予定を作る. */
def createAt(s: State, r: ResourceDto, e: dom.Event): Unit = if (r.active) {
  val me = e.asInstanceOf[dom.MouseEvent]
  val el = e.currentTarget.asInstanceOf[dom.HTMLElement]
  val x = me.clientX - el.getBoundingClientRect().left
  val m = math.max(0, math.min(23 * 60 + 30, (x / HourPx * 60).toInt / 30 * 30))
  Store.create(s.date.v, m, m + 60, resources = List(r))
}

def nowStyle(s: State) = s.now.mapC { _ =>
  if (s.date.v != Cal.today()) "display: none"
  else s"left: ${Cal.minutesOf(new js.Date().toISOString()) * HourPx / 60.0}px"
}

def trackStyle: String = s"width: ${24 * HourPx}px"
def hourStyle: String = s"width: ${HourPx}px"
def nameStyle: String = s"width: ${NameW}px; min-width: ${NameW}px"
def dotStyle(r: ResourceDto): String = s"background: ${r.color}"
def rowClass(r: ResourceDto): String = if (r.active) "row" else "row off"
def sub(r: ResourceDto): String =
  (List(ResourceKind.label(r.kind)) ++ List(r.location.trim).filter(_.nonEmpty) ++ r.capacity.map(c => s"${c}人") ++
    (if (r.active) Nil else List("受付停止"))).mkString("・")

def saved(s: State): Unit = { s.editing := None; reload(s) }
</script>

<template>
  <div class="rv">
    <div class="bar-top">
      <button class="today" @click="s.date := Cal.today()">今日</button>
      <button class="ghost round" title="前の日" @click="step(s, -1)">‹</button>
      <button class="ghost round" title="次の日" @click="step(s, 1)">›</button>
      <input type="date" v-model="s.date" class="date">
      <h1 class="title">{{ Cal.longLabel(s.date.v) }}</h1>
      <span class="grow"></span>
      <div class="segs">
        <button v-for="k in kinds" :class="kindClass(s, k._1)" @click="s.kind := k._1">{{ k._2 }}</button>
      </div>
      <button v-if="isAdmin" class="primary" @click="s.editing := Some(None)">＋ 会議室・備品を追加</button>
    </div>
    <p class="muted small hint">空いているところを押すと、その会議室・備品を押さえた予定を作れます。予定の編集の画面でも選べます。</p>
    <div v-if="empty(s)" class="empty">
      <p>会議室・備品はまだ登録されていません。</p>
      <p v-if="isAdmin" class="muted small">「＋ 会議室・備品を追加」から登録してください。</p>
      <p v-if="isAdmin.mapC(!_)" class="muted small">登録は管理者が行います。</p>
    </div>
    <div v-if="empty(s).mapC(!_)" class="board" ref="s.body">
      <div class="head">
        <div class="name sticky" :style="nameStyle"></div>
        <div class="track" :style="trackStyle">
          <div v-for="h in hours" class="hh" :style="hourStyle"><span>{{ Cal.hm(h * 60) }}</span></div>
        </div>
      </div>
      <div v-for="r in rows(s)" :key="r.id" :class="rowClass(r)">
        <div class="name sticky" :style="nameStyle">
          <span class="dot" :style="dotStyle(r)"></span>
          <div class="nm grow"><div class="n" :title="r.description">{{ r.name }}</div><div class="muted small">{{ sub(r) }}</div></div>
          <button v-if="isAdmin" class="ghost small" title="編集" @click="s.editing := Some(Some(r))">⋮</button>
        </div>
        <div class="track lane" :style="trackStyle" @click.self="createAt(s, r, event)">
          <div v-for="h in hours" class="cell" :style="hourStyle"></div>
          <div v-for="b in barsOf(s, r)" :class="barClass(b)" :style="barStyle(s, b, r)" :title="barTip(b)" @click.stop="openBooking(b)">{{ barText(b) }}</div>
          <div class="now" :style="nowStyle(s)"></div>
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
.row.off { opacity: .55; }
.sticky { position: sticky; left: 0; z-index: 2; background: var(--surface); border-right: 1px solid var(--line); }
.name { display: flex; align-items: center; gap: .5rem; padding: .3rem .5rem; box-sizing: border-box; }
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
.bar.hidden { cursor: default; opacity: .7; background-image: repeating-linear-gradient(45deg, rgba(255,255,255,.18) 0 6px, transparent 6px 12px); }
.now { position: absolute; top: 0; bottom: 0; width: 2px; background: #ea4335; z-index: 1; pointer-events: none; }
@media (max-width: 720px) {
  .rv { padding: .4rem; }
  .title { font-size: 1rem; }
}
</style>
