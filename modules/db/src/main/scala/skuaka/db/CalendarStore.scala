package skuaka.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.auth.SecretBox
import sbirds.shared.AppError
import skuaka.shared.*

import java.util.UUID

/** カレンダーの1行（自分から見たもの. role はチームへの公開から加えたものなら公開の範囲）. */
final case class CalendarRow(id: UUID,
                             ownerId: UUID,
                             name: String,
                             description: String,
                             color: String,
                             primary: Boolean,
                             publicToken: Option[String],
                             publicAccess: String,
                             teamAccess: String,
                             role: String,
                             viaTeam: Boolean,
                             myColor: Option[String],
                             visible: Boolean,
                             sourceUrl: Option[String] = None,
                             syncedAt: Option[java.time.Instant] = None,
                             syncError: Option[String] = None,
                             syncErrorCode: Option[String] = None) {

  /** iCalendar の URL を購読したカレンダー（予定は読み取りだけ）. */
  def subscribed: Boolean = sourceUrl.isDefined

  /** 予定を入れられるか（編集の権限があり、購読したものでない）. */
  def writable: Boolean = CalRole.rank(role) >= CalRole.rank(CalRole.Edit) && !subscribed
}

/** 読みに行く購読（カレンダー・所有者・URL・前に読んだときの ETag か Last-Modified）. */
final case class Subscription(calendarId: UUID, ownerId: UUID, url: String, validator: Option[String] = None)

/** チームに公開されたカレンダー（自分の一覧に入っているか）. */
final case class TeamCalendarRow(id: UUID,
                                 ownerId: UUID,
                                 name: String,
                                 description: String,
                                 color: String,
                                 primary: Boolean,
                                 access: String,
                                 added: Boolean)

object CalendarStore {

  /** 1人が持てるカレンダーの数（購読したものを含む）. */
  val MaxOwned = 100
}

/**
 * カレンダー・共有の相手・表示の設定.
 * 公開リンクの値は、引くためのハッシュ（public_token_hash）と表示し直すための暗号文（public_token_enc）で持ち、
 * 購読する iCalendar の URL は暗号文（source_url_enc）で持つ（Secrets）.
 */
final class CalendarStore(xa: Transactor[IO], users: UserStore, secrets: Secrets) extends TxStore(xa) {

  // public_token・source_url は移す前の平文. 末尾の 2 つの暗号文と合わせて open で開く
  private val cols =
    fr"c.id, c.owner_id, c.name, c.description, c.color, c.is_primary, c.public_token, c.public_access, c.team_access," ++
      Member.role("c", "m") ++
      fr", m.role = 'team', m.color, m.visible, c.source_url, c.source_synced_at, c.source_error, c.source_error_code," ++
      fr"c.public_token_enc, c.source_url_enc"

  /** 購読したカレンダーか（別名 c）. */
  private val subscribedSql = fr"(c.source_url_enc is not null or c.source_url is not null)"

  private def openToken(id: UUID, enc: Option[String], plain: Option[String]): Option[String] =
    secrets.open("calendar", "public_token_enc", id)(enc, plain)

  /** 購読の URL を開く（開けなくても購読したカレンダーのままにする. 読み直しは失敗の理由に残る）. */
  private def openSource(id: UUID, enc: Option[String], plain: Option[String]): Option[String] =
    secrets.open("calendar", "source_url_enc", id)(enc, plain).orElse(enc.as(""))

  private def open(r: CalendarRow, tokenEnc: Option[String], sourceEnc: Option[String]): CalendarRow =
    r.copy(publicToken = openToken(r.id, tokenEnc, r.publicToken), sourceUrl = openSource(r.id, sourceEnc, r.sourceUrl))

  private def rows(q: Fragment): Query0[CalendarRow] =
    q.query[(CalendarRow, Option[String], Option[String])].map((r, t, u) => open(r, t, u))

  /** 自分のカレンダー（ログインのたびに確かめ、なければ作る）. */
  def ensurePrimary(u: User): IO[Unit] = tx(
    sql"select exists(select 1 from calendar where owner_id = ${u.id} and is_primary)".query[Boolean].unique.flatMap {
      has =>
        if has then ().pure[ConnectionIO]
        else createC(u.id, CalendarReq(u.name, Palette.Default, "", Some(TeamAccess.Busy)), primary = true).void
    }
  )

  private def createC(owner: UUID, r: CalendarReq, primary: Boolean): ConnectionIO[UUID] = {
    val id = UUID.randomUUID()
    val access = r.teamAccess.getOrElse(TeamAccess.None)
    sql"""insert into calendar (id, owner_id, name, description, color, is_primary, team_access)
          values ($id, $owner, ${r.name}, ${r.description}, ${r.color}, $primary, $access)
          on conflict do nothing""".update.run *>
      sql"insert into calendar_member (calendar_id, user_id, role) values ($id, $owner, 'owner') on conflict do nothing".update.run.as(
        id
      )
  }

  def create(owner: UUID, r: CalendarReq): IO[UUID] = tx(createC(owner, r, primary = false))

  /** iCalendar の URL を購読するカレンダーを作る. */
  def createSubscribed(owner: UUID, r: CalendarReq, url: String): IO[UUID] =
    tx(createC(owner, r, primary = false).flatTap(id =>
      sql"update calendar set source_url_enc = ${secrets.seal("calendar", "source_url_enc", id)(url)} where id = $id".update.run
    ))

  /**
   * 読みに行く時期の来た購読を、最後に読んだのが古い順に limit 件まで取り、読みに行った印（source_synced_at）を付ける.
   * 複数のノードで同時に動いても、同じ購読を二重に読まない（skip locked）.
   */
  def claimDue(before: java.time.Instant, limit: Int): IO[List[Subscription]] = tx(
    (fr"""update calendar set source_synced_at = now() where id in (
            select id from calendar c where""" ++ subscribedSql ++
      fr"""and (source_synced_at is null or source_synced_at < $before)
            order by source_synced_at nulls first limit $limit for update skip locked)
          returning id, owner_id, source_url_enc, source_url, source_etag""")
      .query[(UUID, UUID, Option[String], Option[String], Option[String])]
      .map((id, owner, enc, plain, etag) => Subscription(id, owner, openSource(id, enc, plain).getOrElse(""), etag))
      .to[List]
  )

  /**
   * 購読を読んだ結果（失敗の理由. 成功なら None）. validator は次に読むときの ETag・Last-Modified（失敗のときは前のまま）.
   * 失敗はコード（source_error_code）と、前の版も読む文言（source_error. 決まった文と数・状態のコードだけ）で持つ.
   */
  def setSynced(id: UUID, error: Option[AppError], validator: Option[String] = None): IO[Unit] = {
    val text = error.map(_.message)
    tx(
      sql"""update calendar set source_synced_at = now(), source_error = $text, source_error_code = ${error.map(
          _.code.code
        )},
             source_etag = case when $text is null then $validator else source_etag end where id = $id""".update.run.void
    )
  }

  def list(uid: UUID): IO[List[CalendarRow]] = tx(
    rows(fr"select" ++ cols ++ fr"""from calendar c join calendar_member m on m.calendar_id = c.id and m.user_id = $uid
          where""" ++ Member.active("c", "m") ++
      fr"""order by (c.owner_id = $uid) desc, c.is_primary desc, c.name""").to[List]
  )

  def get(uid: UUID, id: UUID): IO[Option[CalendarRow]] = tx(rows(fr"select" ++ cols ++
    fr"from calendar c join calendar_member m on m.calendar_id = c.id and m.user_id = $uid where c.id = $id and" ++
    Member.active("c", "m")).option)

  /** カレンダーの所有者. */
  def ownerOf(id: UUID): IO[Option[UUID]] = tx(sql"select owner_id from calendar where id = $id".query[UUID].option)

  def owners(ids: List[UUID]): IO[Map[UUID, UserBrief]] = tx(users.briefs(ids))

  def update(id: UUID, r: CalendarReq): IO[Unit] = tx(
    (fr"update calendar set name = ${r.name}, description = ${r.description}, color = ${r.color}" ++
      r.teamAccess.fold(Fragment.empty)(a => fr", team_access = $a") ++ fr"where id = $id").update.run.void
  )

  def setPrefs(uid: UUID, id: UUID, p: CalendarPrefReq): IO[Unit] = tx {
    val sets =
      List(p.color.map(c => fr"color = ${Option(c).filter(_.nonEmpty)}"), p.visible.map(v => fr"visible = $v")).flatten
    if sets.isEmpty then ().pure[ConnectionIO]
    else (fr"update calendar_member" ++ Sql.set(sets) ++ fr"where calendar_id = $id and user_id = $uid").update.run.void
  }

  def delete(id: UUID): IO[Unit] = tx(sql"delete from calendar where id = $id and not is_primary".update.run.void)

  def members(id: UUID): IO[List[MemberDto]] = tx(
    (fr"select u.id, u.name, u.email," ++ UserCols.avatar("u") ++
      fr""", m.role from calendar_member m join app_user u on u.id = m.user_id
          where m.calendar_id = $id and m.role <> 'team' order by (m.role = 'owner') desc, u.name""")
      .query[(UUID, String, Option[String], Option[String], String)].map((i, n, e, a, r) =>
        MemberDto(UserBrief(i, n, e, a), r)
      ).to[List]
  )

  /** 共有する・権限を変える. 変更の権限より下にしたら、その人が設定した通知先を止める（HookStore.disableFor）. */
  def setMember(id: UUID, uid: UUID, role: String): IO[Unit] = tx(
    sql"""insert into calendar_member (calendar_id, user_id, role) values ($id, $uid, $role)
          on conflict (calendar_id, user_id) do update set role = excluded.role where calendar_member.role <> 'owner'""".update.run *>
      HookStore.disableFor(uid, Some(id)).whenA(CalRole.rank(role) < CalRole.rank(CalRole.Edit))
  )

  /** 共有から外す（所有者は外せない）. その人が設定した通知先も止める. */
  def removeMember(id: UUID, uid: UUID): IO[Unit] =
    tx(
      sql"delete from calendar_member where calendar_id = $id and user_id = $uid and role <> 'owner'".update.run.flatMap(
        n => HookStore.disableFor(uid, Some(id)).whenA(n > 0)
      )
    )

  /** 持っているカレンダーの数と、そのうち URL を購読したものの数（作る数の上限を確かめる）. */
  def ownedCounts(uid: UUID): IO[(Int, Int)] = tx(
    (fr"select count(*)::int, count(*) filter (where" ++ subscribedSql ++
      fr")::int from calendar c where owner_id = $uid")
      .query[(Int, Int)].unique
  )

  /**
   * ほかの人がチームに公開しているカレンダー. q は持ち主の名前・メールアドレスかカレンダーの名前（空ならすべて）.
   * 持ち主の名前の順、同じ人ならメインのカレンダーを先に.
   */
  def team(uid: UUID, q: String, limit: Int): IO[List[TeamCalendarRow]] = tx {
    val like = Sql.like(q)
    val find = if q.trim.isEmpty then Fragment.empty
    else fr"and (u.name ilike $like or u.email ilike $like or c.name ilike $like)"
    (fr"""select c.id, c.owner_id, c.name, c.description, c.color, c.is_primary, c.team_access, m.user_id is not null
          from calendar c join app_user u on u.id = c.owner_id and not u.disabled and u.idp_revoked_at is null
          left join calendar_member m on m.calendar_id = c.id and m.user_id = $uid
          where c.team_access <> 'none' and c.owner_id <> $uid""" ++ find ++
      fr"order by u.name, c.is_primary desc, c.name limit $limit").query[TeamCalendarRow].to[List]
  }

  /**
   * チームに公開されたカレンダーを自分の一覧に加える（公開されていなければ false. 共有されていればそのまま）.
   * 自分の画面での色は、一覧でまだ使っていない色にする（同じ既定の色ばかりで見分けられなくならないように）.
   */
  def addTeam(uid: UUID, id: UUID): IO[Boolean] = tx(
    sql"""select coalesce(m.color, c.color) from calendar_member m join calendar c on c.id = m.calendar_id where m.user_id = $uid"""
      .query[String].to[List].flatMap { used =>
        val order = Palette.colors.drop(4) ++ Palette.colors.take(4) // 若葉色から（赤は警告に見えるので後に）
        val free = order.map(_._1).filterNot(c => used.exists(_.equalsIgnoreCase(c)))
        val color = free.headOption.getOrElse(order(used.size % order.size)._1)
        sql"""insert into calendar_member (calendar_id, user_id, role, color)
              select id, $uid, 'team', case when lower(color) = lower($color) then null else $color end
              from calendar where id = $id and team_access <> 'none' and owner_id <> $uid
              on conflict do nothing""".update.run
      }.flatMap(n =>
        if n > 0 then true.pure[ConnectionIO]
        else
          sql"select exists(select 1 from calendar where id = $id and team_access <> 'none' and owner_id <> $uid)".query[
            Boolean
          ].unique
      )
  )

  /** 公開リンクの範囲を変える. newToken があれば秘密の値をそれにする（なければ今の値. 公開していなければ公開しない）. */
  def setPublic(id: UUID, access: String, newToken: Option[String]): IO[Unit] = tx(newToken match {
    case Some(t) =>
      sql"""update calendar set public_access = $access, public_token = null, public_token_hash = ${SecretBox.hash(t)},
            public_token_enc = ${secrets.seal("calendar", "public_token_enc", id)(t)} where id = $id""".update.run.void
    case None => sql"update calendar set public_access = $access where id = $id".update.run.void
  })

  def stopPublic(id: UUID): IO[Unit] = tx(
    sql"update calendar set public_token = null, public_token_hash = null, public_token_enc = null where id = $id".update.run.void
  )

  /** 公開リンクの秘密の値からカレンダー（持ち主はメールアドレスを除く. 持ち主が無効にされて（IdP で止められて）いれば見せない）. */
  def byPublicToken(token: String): IO[Option[PublicCalendarDto]] = tx(
    sql"""select c.id, c.name, c.description, c.color, u.id, u.name, c.public_access from calendar c join app_user u on u.id = c.owner_id
          where (c.public_token_hash = ${SecretBox.hash(
        token
      )} or c.public_token = $token) and not u.disabled and u.idp_revoked_at is null"""
      .query[(UUID, String, String, String, UUID, String, String)].map((i, n, d, c, ui, un, a) =>
        PublicCalendarDto(i, n, d, c, UserBrief(ui, un, None, None), a)
      )
      .option
  )
}
