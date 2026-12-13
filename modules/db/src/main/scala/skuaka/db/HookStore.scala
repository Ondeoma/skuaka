package skuaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import skuaka.shared.*

import java.time.Instant
import java.util.UUID

/**
 * カレンダーの通知先. kind は HookKind. ownerId は stui のチャンネルに投稿するときに連携を使う人.
 * createdBy は最後に送り先を決めた人（作った人・変えた人）.
 */
final case class HookRow(id: UUID,
                         calendarId: UUID,
                         kind: String,
                         name: String,
                         url: String,
                         secret: String,
                         events: List[String],
                         enabled: Boolean,
                         ownerId: Option[UUID],
                         channelId: Option[String],
                         channelName: Option[String],
                         createdBy: Option[UUID] = None)

/** DB の1行（url・secret は暗号文と、移す前の平文）. */
private[db] final case class HookRaw(id: UUID,
                                     calendarId: UUID,
                                     kind: String,
                                     name: String,
                                     urlEnc: Option[String],
                                     url: Option[String],
                                     secretEnc: Option[String],
                                     secret: Option[String],
                                     events: List[String],
                                     enabled: Boolean,
                                     ownerId: Option[UUID],
                                     channelId: Option[String],
                                     channelName: Option[String],
                                     createdBy: Option[UUID])

/** 送信待ちの1件（通知先の設定を合わせて読む）. allowed は、設定した人がまだ送ってよい人か（HookStore.allowed）. */
final case class HookDelivery(id: UUID, event: String, payload: Json, attempts: Int, allowed: Boolean, hook: HookRow)

/** 保存する通知先の中身（確かめた後のもの）. */
final case class HookSave(kind: String,
                          name: String,
                          url: String,
                          events: List[String],
                          enabled: Boolean,
                          ownerId: Option[UUID],
                          channelId: Option[String],
                          channelName: Option[String])

/**
 * カレンダーの通知先（stui のチャンネル・stui の受信 Webhook・Webhook）と送信待ち.
 * 送り先の URL と署名の鍵は暗号化して持つ（url_enc・secret_enc. Secrets）.
 */
final class HookStore(xa: Transactor[IO], secrets: Secrets) extends TxStore(xa) {

  /** 送信を諦めるまでの回数. */
  val MaxAttempts = 8

  private val cols =
    fr"""h.id, h.calendar_id, h.kind, h.name, h.url_enc, h.url, h.secret_enc, h.secret, h.events, h.enabled, h.owner_id,
        h.channel_id, h.channel_name, h.created_by"""

  /** 暗号文を開いた行（開けない値は空. 送ると失敗の記録に残る）. */
  private def open(r: HookRaw): HookRow = {
    def col(c: String, enc: Option[String], plain: Option[String]) =
      secrets.open("calendar_hook", c, r.id)(enc, plain).getOrElse("")
    HookRow(
      r.id,
      r.calendarId,
      r.kind,
      r.name,
      col("url_enc", r.urlEnc, r.url),
      col("secret_enc", r.secretEnc, r.secret),
      r.events,
      r.enabled,
      r.ownerId,
      r.channelId,
      r.channelName,
      r.createdBy
    )
  }

  private def seal(id: UUID, column: String, v: String): Option[String] =
    secrets.sealOpt("calendar_hook", column, id)(v)

  /**
   * 送ってよい通知先か（別名 h）: 送り先を決めた人（created_by）と、stui の連携を使う人（owner_id）が、
   * 無効にされて（IdP で止められて）おらず、まだそのカレンダーの所有者か変更の権限を持っていること.
   * 共有から外した人・閲覧に下げた人が足した送り先へ、予定の中身を送り続けないようにする.
   */
  private val allowed: Fragment = {
    def editor(col: String) = Fragment.const(
      s"""exists (select 1 from calendar_member am join app_user au on au.id = am.user_id and not au.disabled and au.idp_revoked_at is null
          where am.calendar_id = h.calendar_id and am.user_id = h.$col and am.role in ('owner', 'edit'))"""
    )
    fr"(h.created_by is not null and" ++ editor("created_by") ++ fr"and (h.owner_id is null or" ++ editor("owner_id") ++
      fr"))"
  }

  def list(calendarId: UUID): IO[List[HookRow]] =
    tx((fr"select" ++ cols ++ fr"from calendar_hook h where h.calendar_id = $calendarId order by h.created_at").query[
      HookRaw
    ].map(open).to[List])

  def get(id: UUID): IO[Option[HookRow]] =
    tx((fr"select" ++ cols ++ fr"from calendar_hook h where h.id = $id").query[HookRaw].map(open).option)

  /** 作る（URL・署名の鍵は暗号化して持ち、平文の列は空にする）. */
  def create(calendarId: UUID, s: HookSave, secret: String, by: UUID): IO[UUID] = tx {
    val id = UUID.randomUUID()
    sql"""insert into calendar_hook (id, calendar_id, kind, name, url, url_enc, secret, secret_enc, events, enabled,
                                     owner_id, channel_id, channel_name, created_by)
          values ($id, $calendarId, ${s.kind}, ${s.name}, null, ${seal(id, "url_enc", s.url)}, null,
                  ${seal(id, "secret_enc", secret)}, ${s.events.toArray}, ${s.enabled},
                  ${s.ownerId}, ${s.channelId}, ${s.channelName}, $by)""".update.run.as(id)
  }

  /** 変える（種類を変えたら secret も作り直したものにする. 変えた人を、送り先を決めた人にする）. */
  def update(id: UUID, s: HookSave, secret: String, by: UUID): IO[Unit] = tx(
    sql"""update calendar_hook set kind = ${s.kind}, name = ${s.name}, url = null, url_enc = ${seal(
        id,
        "url_enc",
        s.url
      )},
          secret = null, secret_enc = ${seal(id, "secret_enc", secret)},
          events = ${s.events.toArray}, enabled = ${s.enabled}, owner_id = ${s.ownerId},
          channel_id = ${s.channelId}, channel_name = ${s.channelName}, created_by = $by where id = $id""".update.run.void
  )

  /** 署名の鍵だけを作り直す. */
  def setSecret(id: UUID, secret: String): IO[Unit] =
    tx(
      sql"update calendar_hook set secret = null, secret_enc = ${seal(id, "secret_enc", secret)} where id = $id".update.run.void
    )

  /** カレンダーの名前（本文に載せる）. */
  def calendarName(id: UUID): IO[Option[String]] =
    tx(sql"select name from calendar where id = $id".query[String].option)

  def delete(id: UUID): IO[Unit] = tx(sql"delete from calendar_hook where id = $id".update.run.void)

  /** できごとを、そのカレンダーの有効で、それを選んだ通知先の送信待ちに積む. 積んだ数. */
  def enqueue(calendarId: UUID, event: String, payload: Json): IO[Int] = tx(
    (fr"""insert into calendar_hook_delivery (id, hook_id, event, payload)
          select gen_random_uuid(), h.id, $event, $payload from calendar_hook h
          where h.calendar_id = $calendarId and h.enabled and $event = any(h.events) and """ ++ allowed).update.run
  )

  /** 1つの通知先だけに積む（テストの送信）. */
  def enqueueOne(hookId: UUID, event: String, payload: Json): IO[Unit] = tx(
    sql"""insert into calendar_hook_delivery (id, hook_id, event, payload)
          values (${UUID.randomUUID()}, $hookId, $event, $payload)""".update.run.void
  )

  /** 通知先ごとの最後の送信. */
  def lastDeliveries(hookIds: List[UUID]): IO[Map[UUID, HookDeliveryDto]] =
    if hookIds.isEmpty then IO.pure(Map.empty)
    else
      tx(sql"""select distinct on (hook_id) hook_id, id, event, created_at, done_at is not null, failed, attempts, status_code, last_error
               from calendar_hook_delivery where hook_id = any(${hookIds.toArray}) order by hook_id, created_at desc"""
        .query[(UUID, UUID, String, Instant, Boolean, Boolean, Int, Option[Int], Option[String])].to[List]).map(
        _.map((h, id, e, at, done, failed, n, code, err) =>
          h -> HookDeliveryDto(id, e, at.toString, done, failed, n, code, err)
        ).toMap
      )

  /** 最近の送信（新しい順）. */
  def deliveries(hookId: UUID, limit: Int): IO[List[HookDeliveryDto]] =
    tx(sql"""select id, event, created_at, done_at is not null, failed, attempts, status_code, last_error
             from calendar_hook_delivery where hook_id = $hookId order by created_at desc limit $limit"""
      .query[(UUID, String, Instant, Boolean, Boolean, Int, Option[Int], Option[String])].to[List]).map(
      _.map((id, e, at, done, failed, n, code, err) => HookDeliveryDto(id, e, at.toString, done, failed, n, code, err))
    )

  /**
   * 送る時刻の来た送信待ちを batch 件まで取り出して送る（複数ノードでも SKIP LOCKED で重ならない）.
   * 失敗したら間を空けて送り直し、MaxAttempts 回で諦める. Skip は送り直さない.
   * 設定した人がもう送ってよい人でなければ（allowed）、送らずに諦める.
   */
  def process(batch: Int)(send: HookDelivery => IO[(OutboxResult, Option[Int])]): IO[Int] =
    processEach(
      (fr"select d.id, d.event, d.payload, d.attempts," ++ allowed ++ fr"," ++ cols ++
        fr"""from calendar_hook_delivery d join calendar_hook h on h.id = d.hook_id
            where d.done_at is null and not d.failed and d.not_before <= now()
            order by d.not_before limit $batch for update of d skip locked""")
        .query[(UUID, String, Json, Int, Boolean, HookRaw)]
        .map((id, e, p, n, ok, h) => HookDelivery(id, e, p, n, ok, open(h))).to[List]
    )(d =>
      if !d.allowed then IO.pure((OutboxResult.Skip(HookStore.NotAllowed), None))
      else send(d).handleError(e => (OutboxResult.Retry(e.getClass.getSimpleName), None))
    ) {
      case (d, (OutboxResult.Sent, code)) =>
        sql"""update calendar_hook_delivery set done_at = now(), attempts = attempts + 1, status_code = $code, last_error = null
              where id = ${d.id}""".update.run
      case (d, (OutboxResult.Skip(r), code)) =>
        sql"""update calendar_hook_delivery set failed = true, attempts = attempts + 1, last_error = $r, status_code = $code
              where id = ${d.id}""".update.run
      case (d, (OutboxResult.Retry(err), code)) =>
        sql"""update calendar_hook_delivery set attempts = attempts + 1, last_error = $err, status_code = $code,
              failed = ${d.attempts + 1 >= MaxAttempts},
              not_before = now() + make_interval(secs => ${Outbox.backoffSeconds(
            d.attempts
          )}) where id = ${d.id}""".update.run
    }

  /** 古い送信の記録を消す（送り終えたか諦めたもの）. */
  def purge(days: Int): IO[Int] = tx(
    sql"""delete from calendar_hook_delivery where created_at < now() - make_interval(days => $days)
          and (done_at is not null or failed)""".update.run
  )
}

object HookStore {

  /** 設定した人が送ってよい人でなくなったときの、送信の記録の理由. */
  val NotAllowed = "通知先を設定した人が、このカレンダーの変更の権限を持っていません（設定し直してください）"

  /**
   * その人が送り先を決めた・連携を使う通知先を止める（calendarId を省くとすべてのカレンダー）. 止めた数.
   * 共有から外す・閲覧に下げる・利用者を無効にするときに使う（所有者が一覧で見て、消すか設定し直す）.
   */
  def disableFor(uid: UUID, calendarId: Option[UUID]): ConnectionIO[Int] =
    (fr"update calendar_hook set enabled = false where enabled and (created_by = $uid or owner_id = $uid)" ++
      calendarId.fold(Fragment.empty)(c => fr"and calendar_id = $c")).update.run
}
