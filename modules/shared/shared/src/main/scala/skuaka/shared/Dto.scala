package skuaka.shared

import io.circe.*

import java.util.UUID

// バックエンド(JVM)と画面(Scala.js)の両方で使う API の型。
// 時刻のある予定の日時は ISO 8601 の UTC の文字列（2026-11-15T01:00:00Z）、終日の予定の日付は "yyyy-MM-dd"（終わりの日を含む）。
// 画面(Scala.js)で java.time を使わないため、どちらも文字列で持つ。

/** skakaUrl は Web 会議（skaka）と連携できるときの skaka の URL. */
final case class ClientConfigDto(devLogin: Boolean, oidc: Boolean, version: String, skakaUrl: Option[String])
  derives Encoder.AsObject, Decoder

/** 兄弟のサービス（skaka・stui）と連携しているか. enabled はサーバーで設定されているか、url は相手の画面の URL. */
final case class LinkStatusDto(enabled: Boolean, connected: Boolean, url: Option[String]) derives Encoder.AsObject,
    Decoder

/**
 * 予定の場所に入れる Web 会議（skaka）の会議室の URL（{skaka の URL}/r/{コード}）.
 * 場所が空なら URL だけ、あれば「{場所} / {URL}」（skaka が予定に会議室を付けるときと同じ書き方）.
 */
object Meeting {
  private def pattern(base: String) = (java.util.regex.Pattern.quote(base.stripSuffix("/") + "/r/") + "([a-z0-9-]+)").r

  /** 場所の中の会議室の URL とコード. */
  def find(location: String, base: String): Option[(String, String)] =
    pattern(base).findFirstMatchIn(location).map(m => (m.matched, m.group(1)))

  def append(location: String, url: String): String = if (location.trim.isEmpty) url else s"${location.trim} / $url"
}

final case class UserBrief(id: UUID, name: String, email: Option[String], avatarUrl: Option[String])
  derives Encoder.AsObject, Decoder

/** avatarUploaded は、自分で保存したアイコンがあるか（なければ avatarUrl は IdP の画像）. */
final case class MeDto(
  id: UUID,
  name: String,
  email: Option[String],
  avatarUrl: Option[String],
  timezone: String,
  avatarUploaded: Boolean,
  /** sbirds のアプリの表示名（slug → 名前. sruru の ID トークンから. 自身は "_self"） */
  appNames: Map[String, String] = Map.empty,
  /** stui と連携しているとき、リマインダー・招待を stui の DM でも受け取るか */
  chatReminders: Boolean = true,
  chatInvites: Boolean = true,
  /** 管理者（会議室・備品を登録・変更できる. IdP のグループが ADMIN_GROUPS に入っている人） */
  admin: Boolean = false)
  derives Encoder.AsObject, Decoder {
  def brief: UserBrief = UserBrief(id, name, email, avatarUrl)
}

/** 保存できるアイコン（画像の種類と大きさの上限）. SVG はスクリプトを含められるので受け付けない. */
object AvatarImage {
  val MaxBytes = 1024 * 1024

  /** 先頭のバイトから画像の種類を決める（PNG・JPEG・GIF・WebP 以外は None）. */
  def detect(b: Array[Byte]): Option[String] = {
    def at(i: Int, xs: Int*): Boolean = b.length >= i + xs.size &&
      xs.zipWithIndex.forall((x, j) => (b(i + j) & 0xff) == x)
    if (at(0, 0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)) Some("image/png")
    else if (at(0, 0xff, 0xd8, 0xff)) Some("image/jpeg")
    else if (at(0, 0x47, 0x49, 0x46, 0x38)) Some("image/gif")
    else if (at(0, 0x52, 0x49, 0x46, 0x46) && at(8, 0x57, 0x45, 0x42, 0x50)) Some("image/webp")
    else None
  }
}

final case class UpdateMeReq(name: Option[String],
                             timezone: Option[String],
                             chatReminders: Option[Boolean] = None,
                             chatInvites: Option[Boolean] = None) derives Encoder.AsObject, Decoder

/** カレンダー・予定の色の候補（値 → 名前）. 新しいカレンダーは Default. */
object Palette {
  val colors: List[(String, String)] = List(
    "#d50000" -> "赤",
    "#e67c73" -> "珊瑚",
    "#f4511e" -> "橙",
    "#f6bf26" -> "黄",
    "#33b679" -> "若葉",
    "#0b8043" -> "緑",
    "#039be5" -> "空",
    "#3f51b5" -> "藍",
    "#7986cb" -> "藤",
    "#8e24aa" -> "紫",
    "#616161" -> "灰"
  )
  val Default = "#039be5"
}

/**
 * カレンダーの権限. owner は所有者（共有・削除）、edit は予定の編集、view は閲覧だけ、
 * busy は予定のある時間だけ（題名・場所・説明・ゲストは見えない. チームへの公開でだけ使う）.
 */
object CalRole {
  val Busy = "busy"
  val View = "view"
  val Edit = "edit"
  val Owner = "owner"
  val all: List[String] = List(Busy, View, Edit, Owner)
  def rank(r: String): Int = r match {
    case Busy => 1
    case View => 2
    case Edit => 3
    case Owner => 4
    case _ => 0
  }
  def label(r: String): String = r match {
    case Busy => "予定あり・なしのみ"
    case View => "閲覧のみ"
    case Edit => "予定の変更"
    case Owner => "所有者"
    case _ => r
  }
}

/** 招待への返事. */
object Rsvp {
  val NeedsAction = "needs_action"
  val Accepted = "accepted"
  val Declined = "declined"
  val Tentative = "tentative"
  val all: List[String] = List(NeedsAction, Accepted, Declined, Tentative)
  def label(r: String): String = r match {
    case NeedsAction => "未回答"
    case Accepted => "参加"
    case Declined => "不参加"
    case Tentative => "未定"
    case _ => r
  }
}

/** チームへの公開の範囲（none: しない / busy: 予定あり・なしのみ / view: 予定の詳細）. */
object TeamAccess {
  val None = "none"
  val Busy = CalRole.Busy
  val View = CalRole.View
  val all: List[String] = List(None, Busy, View)
  def label(a: String): String = a match {
    case Busy => "予定あり・なしのみ"
    case View => "予定の詳細"
    case _ => "公開しない"
  }

  /** 予定あり・なしのみの予定の題名. */
  val BusyTitle = "予定あり"
}

/**
 * カレンダー. color はカレンダーの色、myColor は自分だけの表示の色、visible は自分の画面に出すか.
 * publicLink はログインしない人への公開リンク（所有者だけに返す. 公開していなければ None）.
 * teamAccess はチームへの公開の範囲、viaTeam はチームへの公開から自分で加えたもの（共有されたのではない）.
 */
final case class CalendarDto(id: UUID,
                             name: String,
                             description: String,
                             color: String,
                             myColor: Option[String],
                             visible: Boolean,
                             role: String,
                             owner: UserBrief,
                             primary: Boolean,
                             publicLink: Option[PublicLinkDto],
                             teamAccess: String,
                             viaTeam: Boolean,
                             subscription: Option[SubscriptionDto] = None) derives Encoder.AsObject, Decoder {
  def displayColor: String = myColor.getOrElse(color)

  /** 予定を入れられるか（編集の権限があり、URL を購読したカレンダーでない）. */
  def writable: Boolean = CalRole.rank(role) >= CalRole.rank(CalRole.Edit) && subscription.isEmpty
}

/**
 * iCalendar の URL を購読したカレンダー（予定は読み取りだけ. 定期的に読み直す）.
 * url は所有者だけに、伏せて返す（Google カレンダーの非公開 URL などは秘密の値なので. ホストと末尾の 4 文字だけ）. syncedAt は最後に読んだ時刻（UTC の ISO 8601）、error は失敗の理由.
 */
final case class SubscriptionDto(url: Option[String], syncedAt: Option[String], error: Option[String])
  derives Encoder.AsObject, Decoder

/** iCalendar の URL を購読する. name を省くと、iCalendar に書かれたカレンダーの名前（なければ URL のホスト名）. */
final case class SubscribeReq(url: String, name: Option[String] = None, color: Option[String] = None)
  derives Encoder.AsObject, Decoder

/**
 * iCalendar の取り込みの結果. created・updated・removed は作った・変えた・消した予定の数（同じファイルを取り込み直すと、変わった予定だけを上書きする）.
 * skipped は読み取れなかった予定、approximated は skuaka で表せない繰り返しを近似した予定の数.
 */
final case class ImportResultDto(created: Int, updated: Int, removed: Int, skipped: Int, approximated: Int)
  derives Encoder.AsObject, Decoder {
  def summary: String = {
    val parts = List(s"新しい予定 $created 件", s"更新 $updated 件") ++
      Option.when(removed > 0)(s"削除 $removed 件") ++ Option.when(skipped > 0)(s"読み取れなかった予定 $skipped 件") ++
      Option.when(approximated > 0)(s"繰り返しを近似した予定 $approximated 件")
    parts.mkString("・")
  }
}

/** 取り込める iCalendar の大きさ（バイト）. */
object IcsImport {
  val MaxBytes: Int = 10 * 1024 * 1024
}

/**
 * ログインしない人への公開リンク. pageUrl は閲覧のページ、icsUrl は iCalendar の配信（どちらも同じ秘密の値）.
 * access は busy（予定あり・なしのみ）か view（予定の詳細）.
 */
final case class PublicLinkDto(pageUrl: String, icsUrl: String, access: String) derives Encoder.AsObject, Decoder

/** 公開リンクを作る・公開の範囲を変える. regenerate なら秘密の値を作り直す（前のリンクは使えなくなる）. */
final case class PublicLinkReq(access: String, regenerate: Boolean = false) derives Encoder.AsObject, Decoder

/** 公開リンクで見るカレンダー（ログインしない人向け. 持ち主のメールアドレスは含めない）. */
final case class PublicCalendarDto(id: UUID,
                                   name: String,
                                   description: String,
                                   color: String,
                                   owner: UserBrief,
                                   access: String)
  derives Encoder.AsObject, Decoder

/** teamAccess を省くと、作成では公開しない、変更では今のまま. */
final case class CalendarReq(name: String, color: String, description: String, teamAccess: Option[String] = None)
  derives Encoder.AsObject, Decoder

/** チームの人が公開しているカレンダー. added は自分の一覧に入っているか（共有されているものも含む）. */
final case class TeamCalendarDto(id: UUID,
                                 name: String,
                                 description: String,
                                 color: String,
                                 owner: UserBrief,
                                 primary: Boolean,
                                 access: String,
                                 added: Boolean) derives Encoder.AsObject, Decoder

final case class CalendarPrefReq(color: Option[String], visible: Option[Boolean]) derives Encoder.AsObject, Decoder

final case class MemberDto(user: UserBrief, role: String) derives Encoder.AsObject, Decoder

final case class MemberReq(user: String, role: String) derives Encoder.AsObject, Decoder

final case class AttendeeDto(user: UserBrief, response: String) derives Encoder.AsObject, Decoder

/** 通知（予定の何分前に知らせるか）. 1つの予定に MaxCount 個まで、4週間前まで. */
object Reminders {
  val MaxCount = 5
  val MaxMinutes = 40320

  /** 重複を除いて、近い順に. */
  def normalize(ms: List[Int]): List[Int] = ms.distinct.sorted
  def label(m: Int): String =
    if (m == 0) "予定の時刻"
    else if (m % 10080 == 0) s"${m / 10080}週間前"
    else if (m % 1440 == 0) s"${m / 1440}日前"
    else if (m % 60 == 0) s"${m / 60}時間前"
    else s"${m}分前"
  def text(ms: List[Int]): String = if (ms.isEmpty) "なし" else ms.map(label).mkString("・")
}

/**
 * 予定の作成・変更. start / end は終日なら日付、そうでなければ UTC の日時. timezone は繰り返しを展開する基準のタイムゾーン.
 * reminders は通知（何分前の一覧. 空なら通知しない）. withMeeting なら、保存したあとで Web 会議（skaka）の会議室を作り、場所に URL を入れる.
 * resources は押さえる会議室・備品（省くと、作成では押さえない、変更では今のまま）. ほかの予約と重なれば 409 で、予定も保存しない.
 */
final case class EventReq(calendarId: UUID,
                          title: String,
                          description: String,
                          location: String,
                          allDay: Boolean,
                          start: String,
                          end: String,
                          timezone: String,
                          color: Option[String],
                          recurrence: Option[Recurrence],
                          attendees: List[UUID],
                          reminders: List[Int],
                          version: Option[Int],
                          withMeeting: Option[Boolean] = None,
                          resources: Option[List[UUID]] = None)
  derives Encoder.AsObject, Decoder

/**
 * 予定（繰り返しの元の定義）. meetingError は、Web 会議の会議室を作れなかったとき（予定は保存してある）.
 * resources は押さえた会議室・備品（予定あり・なしのみの予定では伏せる）.
 */
final case class EventDto(id: UUID,
                          calendarId: UUID,
                          title: String,
                          description: String,
                          location: String,
                          allDay: Boolean,
                          start: String,
                          end: String,
                          timezone: String,
                          color: Option[String],
                          recurrence: Option[Recurrence],
                          attendees: List[AttendeeDto],
                          reminders: List[Int],
                          organizer: UserBrief,
                          canEdit: Boolean,
                          myResponse: Option[String],
                          version: Int,
                          busy: Boolean = false,
                          meetingError: Option[String] = None,
                          resources: List[ResourceDto] = Nil)
  derives Encoder.AsObject, Decoder

/**
 * 画面に並べる1回分の予定（繰り返しを展開したもの）.
 * occurrence はこの回の元の開始（繰り返しの「この予定だけ」の変更・削除で使う）.
 * invited は、カレンダーを見られないが招待されているので見える予定.
 * busy は、予定あり・なしだけ見えるカレンダーの予定（題名などは伏せてある）.
 */
final case class OccurrenceDto(eventId: UUID,
                               calendarId: UUID,
                               title: String,
                               location: String,
                               allDay: Boolean,
                               start: String,
                               end: String,
                               color: Option[String],
                               recurring: Boolean,
                               occurrence: String,
                               canEdit: Boolean,
                               invited: Boolean,
                               myResponse: Option[String],
                               reminders: List[Int],
                               guests: Int,
                               busy: Boolean = false) derives Encoder.AsObject, Decoder

final case class RsvpReq(response: String) derives Encoder.AsObject, Decoder

/** 繰り返しの変更・削除の範囲. */
object EditScope {
  val All = "all"
  val This = "this"
  val Following = "following"
}

/** API トークン. scope は read（参照だけ）か write（変更も）. 日時は UTC の ISO 8601. oauthClient は連携（OAuth の認可）で発行したときのクライアント. */
object TokenScope {
  val Read = "read"
  val Write = "write"
  val all: List[String] = List(Read, Write)
  def label(s: String): String = if (s == Write) "読み書き" else "参照のみ"
}

final case class ApiTokenDto(id: UUID,
                             name: String,
                             prefix: String,
                             scope: String,
                             createdAt: String,
                             expiresAt: Option[String],
                             lastUsedAt: Option[String],
                             oauthClient: Option[String] = None) derives Encoder.AsObject, Decoder

/** 管理者が見る利用者（無効にした人も含む）. lastLoginAt は最後にログインした時刻（UTC の ISO 8601）. idpRevoked は IdP（sruru）で止めている. */
final case class AdminUserDto(id: UUID,
                              name: String,
                              email: Option[String],
                              admin: Boolean,
                              disabled: Boolean,
                              lastLoginAt: Option[String],
                              idpRevoked: Boolean = false)
  derives Encoder.AsObject, Decoder

/** 利用者を無効にする・戻す. */
final case class UserDisabledReq(disabled: Boolean) derives Encoder.AsObject, Decoder

final case class ApiTokenReq(name: String, scope: String, expiresInDays: Option[Int]) derives Encoder.AsObject, Decoder

/** 作ったときだけ token（秘密の値）を返す. */
final case class ApiTokenCreated(info: ApiTokenDto, token: String) derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- カレンダーの通知先（stui・Webhook）

/** 通知先の種類. */
object HookKind {

  /** stui のチャンネル（設定した人の stui との連携で、ボット「skuaka」として投稿する）. */
  val Stui = "stui"

  /** stui の受信 Webhook の URL. */
  val StuiHook = "stui_hook"

  /** 任意の URL に、署名付きの JSON を送る. */
  val Url = "url"

  val all: List[String] = List(Stui, StuiHook, Url)

  def label(k: String): String = k match {
    case Stui => "stui のチャンネル"
    case StuiHook => "stui の受信 Webhook"
    case _ => "Webhook"
  }
}

/** 通知先に送るできごと（Webhook の本文の type と X-Skuaka-Event）. */
object HookEvent {
  val Reminder = "event.reminder"
  val Created = "event.created"
  val Updated = "event.updated"
  val Deleted = "event.deleted"

  /** 「テストを送る」. */
  val Ping = "ping"

  val all: List[String] = List(Reminder, Created, Updated, Deleted)

  def label(e: String): String = e match {
    case Reminder => "リマインダー（予定の通知の時刻）"
    case Created => "予定の追加"
    case Updated => "予定の変更"
    case Deleted => "予定の削除"
    case Ping => "テスト"
    case other => other
  }
}

/**
 * カレンダーの通知先. url は kind が url のときはそのまま、stui_hook のときは伏せて返す（受信 Webhook の URL はそれ自体が鍵なので）.
 * secret（署名の秘密の値. kind が url のとき）は、作ったときと作り直したときの応答でだけ返す（ほかは空. hasSecret であるかが分かる）.
 * owner は stui のチャンネルに投稿するときに連携を使う人. createdBy は最後に送り先を決めた人. last は最後の送信.
 * その人が共有から外れる・閲覧に下がると、通知先は止まる（送らない）.
 */
final case class HookDto(id: UUID,
                         kind: String,
                         name: String,
                         url: String,
                         secret: String,
                         events: List[String],
                         enabled: Boolean,
                         channelId: Option[String],
                         channelName: Option[String],
                         owner: Option[UserBrief],
                         last: Option[HookDeliveryDto],
                         createdBy: Option[UserBrief] = None,
                         hasSecret: Boolean = false)
  derives Encoder.AsObject, Decoder

/** 通知先を作る・変える. url は stui_hook・url のとき（変えるときに空か、伏せた形のままなら今の URL のまま）. channelId・channelName は stui のとき. */
final case class HookReq(kind: String,
                         name: String,
                         url: String,
                         events: List[String],
                         enabled: Boolean,
                         channelId: Option[String] = None,
                         channelName: Option[String] = None)
  derives Encoder.AsObject, Decoder

/** 送信の記録. at は積んだ時刻（UTC の ISO 8601）. error は失敗の理由、failed は諦めたか. */
final case class HookDeliveryDto(id: UUID,
                                 event: String,
                                 at: String,
                                 done: Boolean,
                                 failed: Boolean,
                                 attempts: Int,
                                 statusCode: Option[Int],
                                 error: Option[String])
  derives Encoder.AsObject, Decoder

/** 投稿先に選べる stui のチャンネル（自分が参加しているもの）. */
final case class StuiChannelDto(id: String, name: String, kind: String) derives Encoder.AsObject, Decoder

// ---------------------------------------------------------------- 会議室・備品の予約

/** 予約できるものの種類. */
object ResourceKind {
  val Room = "room"
  val Equipment = "equipment"
  val all: List[String] = List(Room, Equipment)
  def label(k: String): String = if (k == Room) "会議室" else "備品"

  /** 色を選ばなかったときの色. */
  def defaultColor(k: String): String = if (k == Room) "#3f51b5" else "#0b8043"
}

/**
 * 会議室・備品. location は置き場所（3階・本社など）、capacity は会議室の定員.
 * active でないものは新しく予約できない（入っている予約はそのまま）.
 */
final case class ResourceDto(id: UUID,
                             kind: String,
                             name: String,
                             description: String,
                             location: String,
                             capacity: Option[Int],
                             color: String,
                             active: Boolean) derives Encoder.AsObject, Decoder {

  /** 「第1会議室（3階・8人）」. */
  def label: String = {
    val extra = List(location.trim).filter(_.nonEmpty) ++ capacity.map(c => s"${c}人")
    if (extra.isEmpty) name else s"$name（${extra.mkString("・")}）"
  }
}

/** 会議室・備品を作る・変える（管理者）. */
final case class ResourceReq(kind: String,
                             name: String,
                             description: String = "",
                             location: String = "",
                             capacity: Option[Int] = None,
                             color: Option[String] = None,
                             active: Boolean = true) derives Encoder.AsObject, Decoder

/**
 * 会議室・備品の予約の1回（繰り返しは展開したもの）. title は予定を見られる人にだけ返す（見られなければ「予約あり」）.
 * organizer は予約した人（だれに相談すればよいか分かるよう、予定を見られなくても返す）.
 * occurrence は予定を見られるときの1回分（画面で詳細を開く）.
 */
final case class BookingDto(resourceId: UUID,
                            eventId: UUID,
                            title: String,
                            allDay: Boolean,
                            start: String,
                            end: String,
                            organizer: Option[UserBrief],
                            occurrence: Option[OccurrenceDto]) derives Encoder.AsObject, Decoder

/** 予定を見られない人に出す、予約の題名. */
object Bookings {
  val HiddenTitle = "予約あり"
}
