<script lang="scala">
import skuaka.web.*
import skuaka.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 会議室・備品の登録・変更・削除（管理者）. res が None なら新しく登録する
case class Props(res: Option[ResourceDto], onSaved: () => Unit, onClose: () => Unit)

case class State(kind: RV[String], name: RV[String], description: RV[String], location: RV[String], capacity: RV[String],
                 color: RV[String], active: RV[Boolean], busy: RV[Boolean] = RV(false))

def initState(props: Props) = {
  val r = props.res
  State(RV(r.fold(ResourceKind.Room)(_.kind)), RV(r.fold("")(_.name)), RV(r.fold("")(_.description)), RV(r.fold("")(_.location)),
    RV(r.flatMap(_.capacity).fold("")(_.toString)), RV(r.fold("")(_.color)), RV(r.forall(_.active)))
}

def heading(props: Props): String = if (props.res.isEmpty) "会議室・備品を追加" else "会議室・備品を編集"
def isRoom(s: State) = s.kind.mapC(_ == ResourceKind.Room)

def req(s: State): ResourceReq = ResourceReq(
  s.kind.v, s.name.v.trim, s.description.v, s.location.v.trim,
  if (s.kind.v == ResourceKind.Room) s.capacity.v.trim.toIntOption else None,
  Option(s.color.v).filter(_.nonEmpty), s.active.v)

def kindChecked(s: State, k: String) = s.kind.mapC(_ == k)

def save(s: State, props: Props): Unit =
  if (s.name.v.trim.isEmpty) Toasts.show("名前を入れてください", error = true)
  else {
    s.busy := true
    val f = props.res.fold(Api.createResource(req(s)))(r => Api.updateResource(r.id, req(s)))
    f.onComplete(_ => s.busy := false)
    Toasts.report(f) { r =>
      Toasts.show(s"「${r.name}」を保存しました")
      props.onSaved()
    }
  }

def remove(props: Props): Unit = props.res.foreach { r =>
  Dialog.confirm(s"「${r.name}」を削除しますか？ 入っている予約は外れます（予定は残ります）。使わなくなっただけなら「予約を受け付ける」を外してください。", "削除") {
    Toasts.report(Api.deleteResource(r.id)) { _ =>
      Toasts.show(s"「${r.name}」を削除しました")
      props.onSaved()
    }
  }
}
</script>

<template>
  <Modal :onClose="_ => props.onClose()">
    <form @submit.prevent="save(s, props)">
      <h2>{{ heading(props) }}</h2>
      <div class="field"><span>種類</span>
        <div class="row">
          <label v-for="k in ResourceKind.all" class="row small"><input type="radio" name="rkind" :checked="kindChecked(s, k)" @change="s.kind := k"> {{ ResourceKind.label(k) }}</label>
        </div>
      </div>
      <label class="field"><span>名前</span><input type="text" v-model="s.name" placeholder="第1会議室・プロジェクター" maxlength="100" v-focus></label>
      <div class="grid2">
        <label class="field"><span>置き場所（任意）</span><input type="text" v-model="s.location" placeholder="3階・本社" maxlength="200"></label>
        <label v-if="isRoom(s)" class="field"><span>定員（任意）</span><input type="number" min="1" max="10000" v-model="s.capacity"></label>
      </div>
      <label class="field"><span>説明（任意）</span><textarea v-model="s.description" rows="3" placeholder="設備（モニター・ホワイトボード）・使い方など"></textarea></label>
      <div class="field"><span>色</span>
        <ColorSwatches :value="s.color.v" :onPick="c => s.color := c" :auto="Some(ResourceKind.defaultColor(s.kind.v))" label="既定の色" />
      </div>
      <label class="row small"><input type="checkbox" v-model="s.active"> 予約を受け付ける（外すと新しく予約できません。入っている予約はそのままです）</label>
      <div class="actions">
        <button v-if="props.res.isDefined" type="button" class="danger" @click="remove(props)">削除</button>
        <span class="grow"></span>
        <button type="button" @click="props.onClose()">キャンセル</button>
        <button type="submit" class="primary" :disabled="s.busy">保存</button>
      </div>
    </form>
  </Modal>
</template>

<style scoped>
h2 { margin-top: 0; }
.grid2 { display: grid; grid-template-columns: 1fr 1fr; gap: 1rem; }
@media (max-width: 720px) { .grid2 { grid-template-columns: 1fr; gap: 0; } }
.actions .grow { flex: 1; }
.row { gap: .6rem; }
</style>
