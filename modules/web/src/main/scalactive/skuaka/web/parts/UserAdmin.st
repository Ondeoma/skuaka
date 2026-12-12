<script lang="scala">
import skuaka.web.*
import skuaka.shared.*

// 利用者の管理（管理者だけ）: IdP で外した人を無効にする（セッション・API トークン・連携を消し、その人が設定した通知先を止める）
case class State(q: RV[String], found: RV[List[AdminUserDto]], search: () => Unit, typed: DebouncedFn[Unit])

def initState() = {
  val q = RV("")
  val found = RV(List.empty[AdminUserDto])
  val latest = useLatest()
  def search(): Unit = Toasts.report(latest(Api.adminUsers(q.v.trim)))(xs => found := xs)
  State(q, found, () => search(), useDebounce[Unit](250)(_ => search()))
}

def mounted(s: State): Unit = s.search()

def typed(s: State, v: String): Unit = {
  s.q := v
  s.typed(())
}

def lastLogin(u: AdminUserDto): String =
  u.lastLoginAt.fold("まだログインしていません")(at => s"最後のログイン: ${Cal.longLabel(Cal.dateOf(at))}")

def set(s: State, u: AdminUserDto, disabled: Boolean): Unit = {
  def run(): Unit = Toasts.report(Api.setUserDisabled(u.id, disabled)) { x =>
    s.found := s.found.v.map(y => if (y.id == x.id) x else y)
    Toasts.show(if (disabled) s"${u.name} さんを無効にしました" else s"${u.name} さんを戻しました")
  }
  if (disabled)
    Dialog.confirm(s"${u.name} さんを無効にしますか？（ログインできなくなり、API トークン・連携を失効させ、この人が設定した通知先を止めます。戻しても、失効させたものは戻りません）", "無効にする")(run())
  else run()
}
</script>

<template>
  <section class="panel">
    <h2>利用者の管理</h2>
    <p class="small">IdP で外した人は、ここで無効にするとすぐに使えなくなります（しない場合も、API トークン・連携は最後のログインから一定の日数で使えなくなります）。</p>
    <input type="search" placeholder="名前・メールアドレスで絞る" :value="s.q.v" @input="typed(s, Dom.value(event))">
    <div v-for="u in s.found" :key="u.id" class="row user">
      <div class="grow">
        <div>{{ u.name }}<span v-if="u.admin" class="muted small">（管理者）</span><span v-if="u.disabled" class="error small">（無効）</span><span v-if="u.idpRevoked" class="error small" title="IdP（sruru）で使えなくなったため止めています。IdP で戻すと自動で戻ります">（IdP で停止中）</span></div>
        <div class="muted small">{{ u.email.getOrElse("") }}　{{ lastLogin(u) }}</div>
      </div>
      <button v-if="u.disabled" class="small" @click="set(s, u, false)">戻す</button>
      <button v-else class="small danger" @click="set(s, u, true)">無効にする</button>
    </div>
  </section>
</template>

<style scoped>
.user { padding: .4rem 0; border-bottom: 1px solid var(--line); align-items: center; }
</style>
