package skuaka.web

import io.circe.*
import io.circe.syntax.*
import org.scalajs.dom
import skuaka.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/** バックエンドの REST API（共通部分は sbirds-lib の ApiBase. 更新の要求に付ける X-Skuaka は Main で Fetch.extraHeaders に入れる）. */
object Api extends sbirds.web.ApiBase {

  // ---------------------------------------------------------------- 認証・自分

  def clientConfig(): Future[ClientConfigDto] = get[ClientConfigDto]("/api/client-config")
  def me(): Future[MeDto] = get[MeDto]("/api/me")
  def devLogin(name: String, email: String, returnTo: String, admin: Boolean = false): Future[Json] =
    post[Json](
      "/auth/dev-login",
      Json.obj("name" -> name.asJson, "email" -> email.asJson, "returnTo" -> returnTo.asJson, "admin" -> admin.asJson)
    )
  def logout(): Future[String] = post[Json]("/auth/logout").map(_.hcursor.get[String]("redirect").getOrElse("/"))
  def users(q: String): Future[List[UserBrief]] = get[List[UserBrief]]("/api/users?q=" + enc(q))
  def updateMe(r: UpdateMeReq): Future[MeDto] = patch[MeDto]("/api/me", r.asJson)

  /** アイコンを保存する（画像そのものを送る）・消す. */
  def uploadAvatar(image: dom.Blob): Future[MeDto] =
    putRaw[MeDto]("/api/me/avatar", image, Some(image.`type`))
  def deleteAvatar(): Future[MeDto] = request(dom.HttpMethod.DELETE, "/api/me/avatar").map(as[MeDto])

  // ---------------------------------------------------------------- カレンダー

  def calendars(): Future[List[CalendarDto]] = get[List[CalendarDto]]("/api/calendars")
  def createCalendar(r: CalendarReq): Future[CalendarDto] = post[CalendarDto]("/api/calendars", r.asJson)
  def updateCalendar(id: UUID, r: CalendarReq): Future[CalendarDto] = put[CalendarDto](s"/api/calendars/$id", r.asJson)
  def calendarPrefs(id: UUID, r: CalendarPrefReq): Future[CalendarDto] =
    patch[CalendarDto](s"/api/calendars/$id/prefs", r.asJson)

  /** 所有者は削除、ほかの人は一覧から外す. */
  def deleteCalendar(id: UUID): Future[Unit] = delete(s"/api/calendars/$id")
  def members(id: UUID): Future[List[MemberDto]] = get[List[MemberDto]](s"/api/calendars/$id/members")
  def setMember(id: UUID, r: MemberReq): Future[List[MemberDto]] =
    post[List[MemberDto]](s"/api/calendars/$id/members", r.asJson)
  def removeMember(id: UUID, user: UUID): Future[Unit] = delete(s"/api/calendars/$id/members/$user")

  /** チームの人が公開しているカレンダーを探す・自分の一覧に加える（外すのは deleteCalendar）. */
  def teamCalendars(q: String): Future[List[TeamCalendarDto]] =
    get[List[TeamCalendarDto]]("/api/team/calendars?q=" + enc(q))
  def addTeamCalendar(id: UUID): Future[CalendarDto] = post[CalendarDto](s"/api/team/calendars/$id")

  /** iCalendar のファイルを取り込む（ファイルはそのまま送る）. */
  def importIcs(id: UUID, file: dom.Blob): Future[ImportResultDto] =
    postRaw[ImportResultDto](s"/api/calendars/$id/import", file, Some("text/calendar"))

  /** iCalendar の URL を購読する・今すぐ読み直す（購読をやめるのは deleteCalendar）. */
  def subscribe(r: SubscribeReq): Future[CalendarDto] = post[CalendarDto]("/api/calendars/subscribe", r.asJson)
  def syncCalendar(id: UUID): Future[CalendarDto] = post[CalendarDto](s"/api/calendars/$id/sync")

  /** ログインしない人への公開リンクを作る・範囲を変える（regenerate で作り直す）・やめる. */
  def setPublicLink(id: UUID, r: PublicLinkReq): Future[CalendarDto] =
    post[CalendarDto](s"/api/calendars/$id/public", r.asJson)
  def stopPublicLink(id: UUID): Future[Unit] = delete(s"/api/calendars/$id/public")

  // ---------------------------------------------------------------- 兄弟のサービス（skaka: Web 会議・stui: チャット）との連携

  def linkStatus(p: String): Future[LinkStatusDto] = get[LinkStatusDto](s"/api/integrations/$p")

  /** 連携を始める（相手の許可の画面へ移り、終わると戻り先へ戻る）. */
  def linkConnectUrl(p: String, returnTo: String): String = s"/api/integrations/$p/connect?returnTo=" + enc(returnTo)
  def disconnectLink(p: String): Future[Unit] = delete(s"/api/integrations/$p/connection")

  /** 投稿先に選べる stui のチャンネル（自分が参加しているもの）. */
  def stuiChannels(): Future[List[StuiChannelDto]] = get[List[StuiChannelDto]]("/api/integrations/stui/channels")

  // ---------------------------------------------------------------- カレンダーの通知先

  def hooks(calId: UUID): Future[List[HookDto]] = get[List[HookDto]](s"/api/calendars/$calId/hooks")
  def createHook(calId: UUID, r: HookReq): Future[List[HookDto]] =
    post[List[HookDto]](s"/api/calendars/$calId/hooks", r.asJson)
  def updateHook(id: UUID, r: HookReq): Future[List[HookDto]] = put[List[HookDto]](s"/api/hooks/$id", r.asJson)
  def deleteHook(id: UUID): Future[Unit] = delete(s"/api/hooks/$id")
  def testHook(id: UUID): Future[Unit] = postUnit(s"/api/hooks/$id/test")
  def regenerateHookSecret(id: UUID): Future[List[HookDto]] = post[List[HookDto]](s"/api/hooks/$id/secret")
  def hookDeliveries(id: UUID): Future[List[HookDeliveryDto]] = get[List[HookDeliveryDto]](s"/api/hooks/$id/deliveries")

  // ---------------------------------------------------------------- 公開リンク（ログインしない人）

  def publicCalendar(token: String): Future[PublicCalendarDto] = get[PublicCalendarDto](s"/api/public/${enc(token)}")
  def publicEvents(token: String, from: String, to: String): Future[List[OccurrenceDto]] =
    get[List[OccurrenceDto]](s"/api/public/${enc(token)}/events?from=$from&to=$to&tz=${enc(Cal.timezone())}")
  def publicEvent(token: String, id: UUID): Future[EventDto] = get[EventDto](s"/api/public/${enc(token)}/events/$id")

  // ---------------------------------------------------------------- 予定

  def events(from: String, to: String): Future[List[OccurrenceDto]] =
    get[List[OccurrenceDto]](s"/api/events?from=$from&to=$to&tz=${enc(Cal.timezone())}")
  def event(id: UUID): Future[EventDto] = get[EventDto](s"/api/events/$id")
  def search(q: String): Future[List[OccurrenceDto]] =
    get[List[OccurrenceDto]](s"/api/events/search?q=${enc(q)}&tz=${enc(Cal.timezone())}")

  private def scoped(id: UUID, scope: Option[(String, String)]): String =
    s"/api/events/$id" + scope.fold("")((sc, occ) => s"?scope=$sc&occurrence=${enc(occ)}")

  def saveEvent(id: Option[UUID], r: EventReq, scope: Option[(String, String)]): Future[EventDto] = id match {
    case None => post[EventDto]("/api/events", r.asJson)
    case Some(id) => put[EventDto](scoped(id, scope), r.asJson)
  }
  def deleteEvent(id: UUID, scope: Option[(String, String)]): Future[Unit] = delete(scoped(id, scope))
  def rsvp(id: UUID, response: String): Future[EventDto] =
    post[EventDto](s"/api/events/$id/rsvp", RsvpReq(response).asJson)

  /** 招待された予定を自分のカレンダーから外す. */
  def leaveEvent(id: UUID): Future[Unit] = delete(s"/api/events/$id/rsvp")

  // ---------------------------------------------------------------- 会議室・備品

  /** all は管理者が予約の受付を止めたものも見るとき. */
  def resources(all: Boolean = false): Future[List[ResourceDto]] =
    get[List[ResourceDto]]("/api/resources" + (if (all) "?all=true" else ""))
  def createResource(r: ResourceReq): Future[ResourceDto] = post[ResourceDto]("/api/resources", r.asJson)
  def updateResource(id: UUID, r: ResourceReq): Future[ResourceDto] = put[ResourceDto](s"/api/resources/$id", r.asJson)
  def deleteResource(id: UUID): Future[Unit] = delete(s"/api/resources/$id")

  /** 予約の一覧（from・to は日付. to は含まない）. */
  def bookings(from: String, to: String): Future[List[BookingDto]] =
    get[List[BookingDto]](s"/api/resources/bookings?from=$from&to=$to&tz=${enc(Cal.timezone())}")

  /** [start, end) にほかの予定が予約している会議室・備品（exclude は編集中の予定）. */
  def availability(start: String, end: String, exclude: Option[UUID]): Future[List[UUID]] =
    get[List[UUID]](
      s"/api/resources/availability?start=${enc(start)}&end=${enc(end)}" + exclude.fold("")(id => s"&exclude=$id")
    )

  // ---------------------------------------------------------------- 利用者の管理（管理者）

  def adminUsers(q: String): Future[List[AdminUserDto]] = get[List[AdminUserDto]]("/api/admin/users?q=" + enc(q))
  def setUserDisabled(id: UUID, disabled: Boolean): Future[AdminUserDto] =
    put[AdminUserDto](s"/api/admin/users/$id/disabled", UserDisabledReq(disabled).asJson)
}
