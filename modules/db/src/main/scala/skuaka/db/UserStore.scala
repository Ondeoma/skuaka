package skuaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skuaka.shared.*

import java.time.Instant
import java.util.UUID

/** avatarUrl は表示するアイコン（保存したものがあればその URL、なければ IdP の画像）. */
final case class User(id: UUID,
                      sub: String,
                      name: String,
                      email: Option[String],
                      avatarUrl: Option[String],
                      timezone: String,
                      disabled: Boolean,
                      avatarUploaded: Boolean,
                      chatReminders: Boolean = true,
                      chatInvites: Boolean = true,
                      admin: Boolean = false,
                      idpRevoked: Boolean = false) {

  /** 使える人（管理者が無効にしていない・IdP で止めていない）. */
  def active: Boolean = !disabled && !idpRevoked

  def me: MeDto = MeDto(
    id,
    name,
    email,
    avatarUrl,
    timezone,
    avatarUploaded,
    chatReminders = chatReminders,
    chatInvites = chatInvites,
    admin = admin
  )
  def brief: UserBrief = me.brief
}

/** app_user の列（別名 a）. */
object UserCols {

  /** 表示するアイコンの URL. 保存したアイコンがあれば /api/users/{id}/avatar?v={版}（版を変えるとブラウザのキャッシュが切り替わる）. */
  def avatar(a: String): Fragment = Fragment.const(
    s"(case when $a.avatar_version is not null then '/api/users/' || $a.id || '/avatar?v=' || $a.avatar_version else $a.avatar_url end)"
  )

  /** 使える人の条件（管理者が無効にしていない・IdP で止めていない）. */
  def active(a: String): Fragment = Fragment.const(s"(not $a.disabled and $a.idp_revoked_at is null)")
}

/** ユーザー・セッション・ログイン途中の状態. */
final class UserStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val cols = fr"app_user.id, sub, name, email," ++ UserCols.avatar("app_user") ++
    fr", timezone, disabled, avatar_version is not null, chat_reminders, chat_invites, is_admin, idp_revoked_at is not null"

  /**
   * ログインのたびに作成・更新する（名前・メール・アイコン・管理者かは IdP の値に合わせる）.
   * ログインできた（IdP が使ってよいと判断した）ので、IdP で止めた印は外す（管理者が付けた disabled は変えない）.
   */
  def upsert(sub: String,
             name: String,
             email: Option[String],
             avatar: Option[String],
             admin: Boolean = false): IO[User] =
    tx(
      (fr"""insert into app_user (id, sub, name, email, avatar_url, is_admin, last_login_at)
          values (${UUID.randomUUID()}, $sub, $name, $email, $avatar, $admin, now())
          on conflict (sub) do update set name = excluded.name, email = excluded.email,
            avatar_url = excluded.avatar_url, is_admin = excluded.is_admin, last_login_at = now(),
            idp_revoked_at = null, idp_revoked_reason = null
          returning""" ++ cols).query[User].unique
    )

  /**
   * まだログインしたことのない IdP の利用者を、共有・ゲストの候補に出せるよう先に登録する（すでにあれば何もしない）.
   * ログインしたときに upsert が名前・アイコン・管理者か・最後のログインを入れる.
   */
  def preRegister(sub: String, name: String, email: Option[String]): IO[Unit] = tx(
    sql"""insert into app_user (id, sub, name, email) values (${UUID.randomUUID()}, $sub, $name, $email)
          on conflict (sub) do nothing""".update.run
  ).void

  def find(id: UUID): IO[Option[User]] = tx(findC(id))

  def findC(id: UUID)
    : ConnectionIO[Option[User]] = (fr"select" ++ cols ++ fr"from app_user where id = $id").query[User].option

  /** ids の利用者（無効にした人も含む. 見つからない ID は除く）. */
  def findMany(ids: List[UUID]): IO[List[User]] =
    if ids.isEmpty then IO.pure(Nil)
    else tx((fr"select" ++ cols ++ fr"from app_user where id = any(${ids.distinct.toArray})").query[User].to[List])

  def briefs(ids: List[UUID]): ConnectionIO[Map[UUID, UserBrief]] =
    if ids.isEmpty then Map.empty[UUID, UserBrief].pure[ConnectionIO]
    else
      (fr"select" ++ cols ++ fr"from app_user where id = any(${ids.distinct.toArray})").query[User].to[List].map(_.map(
        u => u.id -> u.brief
      ).toMap)

  def briefsOf(ids: List[UUID]): IO[Map[UUID, UserBrief]] = tx(briefs(ids))

  /** 名前・メールで探す（共有・ゲストの候補）. */
  def search(q: String, limit: Int): IO[List[UserBrief]] = tx {
    val like = Sql.like(q)
    (fr"select" ++ cols ++
      fr"from app_user where" ++ UserCols.active("app_user") ++
      fr"and (name ilike $like or email ilike $like) order by name limit $limit")
      .query[User].to[List].map(_.map(_.brief))
  }

  /** メールアドレス・ID で1人を決める（共有の相手の指定. 無効にした人は除く）. */
  def resolve(s: String): IO[Option[User]] = tx {
    val t = s.trim
    scala.util.Try(UUID.fromString(t)).toOption match {
      case Some(id) => findC(id).map(_.filter(_.active))
      case None => (fr"select" ++ cols ++
          fr"from app_user where" ++ UserCols.active("app_user") ++
          fr"and lower(email) = lower($t) order by last_login_at desc nulls last limit 1")
          .query[User].option
    }
  }

  def updateMe(id: UUID,
               name: Option[String],
               timezone: Option[String],
               chatReminders: Option[Boolean] = None,
               chatInvites: Option[Boolean] = None): IO[Unit] = tx {
    val sets = List(
      name.map(_.trim).filter(_.nonEmpty).map(v => fr"name = $v"),
      timezone.map(v => fr"timezone = $v"),
      chatReminders.map(v => fr"chat_reminders = $v"),
      chatInvites.map(v => fr"chat_invites = $v")
    ).flatten
    if sets.isEmpty then ().pure[ConnectionIO]
    else (fr"update app_user" ++ Sql.set(sets) ++ fr"where id = $id").update.run.void
  }

  // ---------------------------------------------------------------- アイコン

  /** アイコンを保存する（版を1つ進める）. */
  def saveAvatar(id: UUID, contentType: String, data: Array[Byte]): IO[Unit] = tx(
    sql"""insert into user_avatar (user_id, content_type, data) values ($id, $contentType, $data)
          on conflict (user_id) do update set content_type = excluded.content_type, data = excluded.data, updated_at = now()""".update.run *>
      sql"update app_user set avatar_version = coalesce(avatar_version, 0) + 1 where id = $id".update.run.void
  )

  /** 保存したアイコンを消す（IdP の画像に戻る）. */
  def deleteAvatar(id: UUID): IO[Unit] = tx(sql"delete from user_avatar where user_id = $id".update.run *>
    sql"update app_user set avatar_version = null where id = $id".update.run.void)

  def avatar(id: UUID): IO[Option[(String, Array[Byte])]] =
    tx(sql"select content_type, data from user_avatar where user_id = $id".query[(String, Array[Byte])].option)

  // ---------------------------------------------------------------- セッション

  /** claims: ID トークンのうち要る項目だけの JSON（LoginResult.sessionClaims. OIDC でログインしたとき）. */
  def createSession(hash: Array[Byte], userId: UUID, claims: Option[String], expires: Instant): IO[Unit] = tx(
    sql"insert into session (token_hash, user_id, sso_claims, expires_at) values ($hash, $userId, $claims, $expires)".update.run.void
  )

  def findSession(hash: Array[Byte], now: Instant): IO[Option[User]] = tx(
    sql"select user_id from session where token_hash = $hash and expires_at > $now".query[UUID].option.flatMap {
      case None => none[User].pure[ConnectionIO]
      case Some(uid) => findC(uid).map(_.filter(_.active))
    }
  )

  /** セッションに持った IdP の項目（sso_claims. OIDC でログインしたとき. 前の版では ID トークンそのもの）. */
  def sessionClaims(hash: Array[Byte]): IO[Option[String]] =
    tx(sql"select coalesce(sso_claims, id_token) from session where token_hash = $hash".query[Option[
      String
    ]].option.map(_.flatten))

  def deleteSession(hash: Array[Byte]): IO[Unit] =
    tx(sql"delete from session where token_hash = $hash".update.run.void)

  def purgeExpired(now: Instant): IO[Unit] = tx(sql"delete from session where expires_at < $now".update.run *>
    sql"delete from login_state where created_at < now() - interval '1 hour'".update.run.void)

  // ---------------------------------------------------------------- API トークン

  private val tokenCols = fr"id, name, prefix, scope, created_at, expires_at, last_used_at, oauth_client"

  private type TokenRow = (UUID, String, String, String, Instant, Option[Instant], Option[Instant], Option[String])

  private def tokenDto(t: TokenRow): ApiTokenDto =
    ApiTokenDto(t._1, t._2, t._3, t._4, t._5.toString, t._6.map(_.toString), t._7.map(_.toString), t._8)

  def createToken(userId: UUID,
                  name: String,
                  prefix: String,
                  hash: Array[Byte],
                  scope: String,
                  expires: Option[Instant]): IO[ApiTokenDto] = tx(
    (fr"insert into api_token (id, user_id, name, prefix, token_hash, scope, expires_at) values (${UUID.randomUUID()}, $userId, $name, $prefix, $hash, $scope, $expires) returning" ++
      tokenCols)
      .query[TokenRow].unique.map(tokenDto)
  )

  /** 失効していないもの（期限切れも含む. 画面で期限切れと分かるように. 連携のトークンは期限が切れても更新されるので含める）. */
  def tokens(userId: UUID): IO[List[ApiTokenDto]] = tx((fr"select" ++ tokenCols ++
    fr"from api_token where user_id = $userId and revoked_at is null order by created_at desc").query[
    TokenRow
  ].to[List].map(_.map(tokenDto)))

  def revokeToken(userId: UUID, id: UUID): IO[Boolean] = tx(
    sql"update api_token set revoked_at = now() where id = $id and user_id = $userId and revoked_at is null".update.run.map(
      _ > 0
    )
  )

  /**
   * 有効なトークンの持ち主とスコープ. 最後に使った日時は1分に1回だけ書く.
   * loginWithin があれば、持ち主がその間に IdP からログインしていなければ使えない
   * （IdP で外された人のトークン・連携が、いつまでも使えないように. 期限のないトークンも含む）.
   */
  def findToken(hash: Array[Byte],
                now: Instant,
                loginWithin: Option[java.time.Duration] = None): IO[Option[(User, UUID, String)]] = tx(
    (fr"""select t.id, t.user_id, t.scope from api_token t join app_user u on u.id = t.user_id
          where t.token_hash = $hash and t.revoked_at is null and (t.expires_at is null or t.expires_at > $now)""" ++
      loginWithin.fold(Fragment.empty)(d => fr"and u.last_login_at > ${now.minus(d)}"))
      .query[(UUID, UUID, String)].option.flatMap {
        case None => none[(User, UUID, String)].pure[ConnectionIO]
        case Some((id, uid, scope)) =>
          sql"update api_token set last_used_at = $now where id = $id and (last_used_at is null or last_used_at < $now - interval '1 minute')".update.run *>
            findC(uid).map(_.filter(_.active).map(u => (u, id, scope)))
      }
  )

  // ---------------------------------------------------------------- 利用者の管理（管理者）

  /** 利用者の一覧（名前・メールで絞る. 無効にした人も含む. id で1人に絞れる）. */
  def adminList(q: String, limit: Int, id: Option[UUID] = None): IO[List[AdminUserDto]] = tx {
    val like = Sql.like(q)
    (fr"""select id, name, email, is_admin, disabled, last_login_at, idp_revoked_at is not null from app_user
          where (name ilike $like or email ilike $like)""" ++ id.fold(Fragment.empty)(i => fr"and id = $i") ++
      fr"order by disabled, name limit $limit")
      .query[(UUID, String, Option[String], Boolean, Boolean, Option[Instant], Boolean)].map((i, n, e, a, d, l, r) =>
        AdminUserDto(i, n, e, a, d, l.map(_.toString), r)
      ).to[List]
  }

  /**
   * 利用者を無効にする・戻す. 無効にするときは、ログインのセッション・API トークン（連携のトークンを含む）・プッシュ通知の端末を消し、
   * その人が設定した通知先を止める（戻しても、消したものは戻らない. ログインし直してもらう）. 見つからなければ false.
   */
  def setDisabled(id: UUID, disabled: Boolean): IO[Boolean] = tx(
    sql"update app_user set disabled = $disabled where id = $id".update.run.flatMap { n =>
      if n == 0 || !disabled then (n > 0).pure[ConnectionIO]
      else
        (sql"delete from session where user_id = $id".update.run *>
          sql"update api_token set revoked_at = now() where user_id = $id and revoked_at is null".update.run *>
          sql"delete from push_subscription where user_id = $id".update.run *>
          HookStore.disableFor(id, None)).as(true)
    }
  )

  // ---------------------------------------------------------------- IdP で使えなくなった人（IdpUserEvents）

  /** IdP で止める・戻す SQL（sbirds-lib の IdpRevokeSql）. */
  private val idp = IdpRevokeSql()

  /**
   * IdP で止める. 印を付け（最初の時刻を残す）、画面のセッションを消す. その人がいなければ何もしない.
   * API トークン・連携のトークン・プッシュ通知の端末・通知先は消さない（使うたび・送るたびに印を見て断る. IdP で戻せばそのまま使える）.
   */
  def idpRevoke(sub: String, reason: String): IO[Unit] = tx(idp.revoke(sub, reason)).void

  /** IdP で戻す. IdP で止めた印だけを外す（管理者が付けた disabled は変えない）. */
  def idpRestore(sub: String): IO[Unit] = tx(idp.restore(sub)).void

  /** IdP との照らし合わせの対象（利用者の sub. 止めた人も含む. 開発用のログインの人は除く）. */
  def oidcSubs: IO[List[String]] = tx(idp.subs())

  // ---------------------------------------------------------------- ログイン途中の状態（OIDC）

  def saveLoginState(state: String, verifier: String, nonce: String, returnTo: String): IO[Unit] = tx(
    sql"insert into login_state (state, verifier, nonce, return_to) values ($state, $verifier, $nonce, $returnTo)".update.run.void
  )

  /** 取り出して消す（1回だけ・15分以内）. */
  def takeLoginState(state: String): IO[Option[(String, String, String)]] = tx(
    sql"""delete from login_state where state = $state and created_at > now() - interval '15 minutes'
          returning verifier, nonce, return_to""".query[(String, String, String)].option
  )
}
