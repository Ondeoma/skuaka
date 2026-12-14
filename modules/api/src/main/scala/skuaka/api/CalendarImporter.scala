package skuaka.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.{Accept, Location}
import sbirds.net.NetGuard
import sbirds.net.NetGuard.Rejected
import skuaka.core.*
import skuaka.db.*
import sbirds.observe.{Log, Metrics}
import sbirds.shared.AppError
import skuaka.shared.*

import java.net.URI
import java.nio.charset.StandardCharsets
import java.time.{Instant, ZoneId, ZoneOffset}
import java.util.UUID
import scala.concurrent.duration.*

/**
 * 外部のカレンダーの取り込み（iCalendar のファイル）と、iCalendar の URL の購読（定期的に読み直す）.
 * 購読の URL は利用者が決めるので、読みに行く前に policy で確かめる（SSRF の対策. 既定は外部に公開されたアドレスだけ.
 * 社内のネットワーク・localhost・クラウドのメタデータなどをサーバーから読ませない）.
 * http には NetGuard.client(policy)（確かめた IP にそのままつなぐ. 転送は追わない）を渡す.
 * 失敗は原因ごとのエラーコード（AppError. 詳しい文は数・状態のコードだけ. 接続先のホスト・IP を含み得る例外の文はログにだけ出す）.
 */
final class CalendarImporter(http: Client[IO],
                             calendars: CalendarStore,
                             events: EventStore,
                             users: UserStore,
                             policy: NetGuard.Policy = NetGuard.Policy.publicOnly,
                             val syncEvery: FiniteDuration = 1.hour,
                             val manualSyncGap: FiniteDuration = CalendarImporter.ManualSyncGap) {

  /** 読み込む iCalendar の大きさの上限と、転送の回数の上限. */
  private val MaxBytes = IcsImport.MaxBytes
  private val MaxRedirects = 3

  /** 取り込んだ予定の行（ゲスト・通知・色は付けない. 長すぎる文字は切る）. */
  private def row(calendarId: UUID, organizer: UUID, e: ParsedEvent): (String, EventRow) =
    e.uid.take(500) -> EventRow.of(
      UUID.randomUUID(),
      calendarId,
      Some(organizer),
      e.title.take(300),
      e.description.take(10000),
      e.location.take(500),
      e.span,
      e.zone,
      None,
      e.rule.map(_.toRrule),
      e.exdates,
      Nil,
      1
    )

  /**
   * iCalendar の文字列をカレンダーに取り込む（元の UID ごとに、なければ作り、あれば上書き）.
   * zone は浮動の時刻（タイムゾーンのない日時）を読むタイムゾーン. removeMissing なら、ファイルにない取り込み済みの予定を消す（購読）.
   * 戻り値の名前は iCalendar に書かれたカレンダーの名前. invalid は iCalendar として読めないときのコード（ファイルか購読か）.
   */
  def importText(calendarId: UUID,
                 organizer: UUID,
                 text: String,
                 zone: ZoneId,
                 removeMissing: Boolean,
                 invalid: ErrorCode =
                   ErrorCode.ImportIcsInvalid): IO[Either[AppError, (ImportResultDto, Option[String])]] =
    parse(text, zone, invalid).flatMap {
      case Left(e) => IO.pure(Left(e))
      case Right(p) =>
        // 同じ UID が重なっていたら後のものを使う（1つの文で同じ行を2回書けないため）
        val rows = p.events.map(row(calendarId, organizer, _)).reverse.distinctBy(_._1).reverse
        events.importEvents(calendarId, rows, removeMissing).map {
          case Some((c, u, r)) =>
            Right(ImportResultDto(c, u, r, p.skipped, p.events.count(_.approximated)) -> p.name)
          case None => Left(AppError(
              ErrorCode.EventLimitReached,
              s"予定が多すぎます（1つのカレンダーに ${EventStore.MaxEventsPerCalendar} 件まで）"
            ))
        }
    }

  /** iCalendar を読む（例外は Left にする）. */
  private def parse(text: String, zone: ZoneId, invalid: ErrorCode): IO[Either[AppError, ParsedCalendar]] =
    IO(IcsParse.parse(text, zone)).attempt.map(_.toOption.flatMap(_.toOption).toRight(AppError(invalid)))

  /** webcal:// を https:// に直し、http(s) の URL か確かめる. */
  def normalize(url: String): Either[AppError, URI] = {
    val s = url.trim.replaceFirst("(?i)^webcals?://", "https://")
    Either.catchNonFatal(URI.create(s)).toOption
      .filter(u =>
        Option(u.getScheme).exists(x => x.equalsIgnoreCase("https") || x.equalsIgnoreCase("http")) &&
          Option(u.getHost).exists(_.nonEmpty)
      )
      .filter(_ => s.length <= 2000)
      .toRight(AppError(ErrorCode.SubscriptionUrlInvalid))
  }

  /** 読みに行ってよい URL か（断る理由は skuaka のコード）. */
  private def check(u: Uri): IO[Either[AppError, Unit]] =
    NetGuard.check(u, policy).map(_.left.map(CalendarImporter.rejected))

  /**
   * URL から iCalendar を読む（転送は MaxRedirects 回まで. 転送先も確かめる）.
   * validator は前に読んだときの ETag・Last-Modified（CalendarImporter.validator の形）. 変わっていなければ（304）本文なしで返す.
   */
  def fetch(uri: URI, validator: Option[String] = None, redirects: Int = 0): IO[Either[AppError, Fetched]] =
    Uri.fromString(uri.toString) match {
      case Left(_) => IO.pure(Left(AppError(ErrorCode.SubscriptionUrlInvalid)))
      case Right(u) =>
        check(u).flatMap {
          case Left(e) => IO.pure(Left(e))
          case Right(_) =>
            val req = Request[IO](Method.GET, u).putHeaders(
              Accept(MediaType.unsafeParse("text/calendar")),
              "User-Agent" -> "skuaka (iCalendar subscription)"
            ).putHeaders(CalendarImporter.conditional(validator)*)
            http.run(req).use { res =>
              res.status match {
                // http4s の isSuccess は転送（3xx）も含むので、2xx だけにする
                case s if s.responseClass == Status.Successful =>
                  res.body.take(MaxBytes.toLong + 1).compile.to(Array).map { b =>
                    if b.length > MaxBytes then
                      Left(AppError(
                        ErrorCode.SubscriptionTooLarge,
                        s"iCalendar が大きすぎます（${MaxBytes / 1024 / 1024}MB まで）"
                      ))
                    else Right(Fetched(Some(new String(b, StandardCharsets.UTF_8)), CalendarImporter.validator(res)))
                  }
                // 前に読んだときから変わっていない
                case Status.NotModified if validator.isDefined => IO.pure(Right(Fetched(None, validator)))
                case s if s.responseClass == Status.Redirection && redirects < MaxRedirects =>
                  res.headers.get[Location].map(l => uri.resolve(l.uri.renderString)) match {
                    case Some(next) =>
                      normalize(next.toString).fold(e => IO.pure(Left(e)), fetch(_, validator, redirects + 1))
                    case None => IO.pure(Left(AppError(ErrorCode.SubscriptionRedirectInvalid)))
                  }
                case s if s.code == 401 || s.code == 403 => IO.pure(Left(AppError(ErrorCode.SubscriptionForbidden)))
                case s if s.code == 404 => IO.pure(Left(AppError(ErrorCode.SubscriptionNotFound)))
                case s if s.responseClass == Status.Redirection =>
                  IO.pure(Left(AppError(ErrorCode.SubscriptionRedirectInvalid)))
                case s =>
                  IO.pure(Left(AppError(ErrorCode.SubscriptionHttpError, s"読めませんでした（${s.code}）")))
              }
            }.timeout(60.seconds).handleErrorWith {
              // 確かめた後に名前の向き先が変わった（つなぐときにも確かめている）
              case r: Rejected => IO.pure(Left(CalendarImporter.rejected(r)))
              // 例外の文言（接続先のホスト・IP が入る）は画面に出さず、ログにだけ残す
              case _: java.util.concurrent.TimeoutException => IO.pure(Left(AppError(ErrorCode.SubscriptionTimeout)))
              case e =>
                Log.report(ErrorCode.SubscriptionFetchFailed, s"${u.host.fold("")(_.value)}: $e").as(
                  Left(AppError(ErrorCode.SubscriptionUnreachable))
                )
            }
        }
    }

  private def zoneOf(uid: UUID): IO[ZoneId] =
    users.find(uid).map(_.flatMap(u => Time.zone(u.timezone)).getOrElse(ZoneOffset.UTC))

  /** 購読を読み直す（失敗の理由はカレンダーに残す）. */
  def sync(s: Subscription): IO[Either[AppError, ImportResultDto]] =
    (for {
      zone <- zoneOf(s.ownerId)
      r <- normalize(s.url).fold(e => IO.pure(Left(e)), fetch(_, s.validator))
      res <- r match {
        case Left(e) => IO.pure(Left(e))
        // 変わっていない（304）: 読み直さない
        case Right(Fetched(None, v)) => IO.pure(Right(ImportResultDto(0, 0, 0, 0, 0) -> v))
        case Right(Fetched(Some(text), v)) =>
          importText(s.calendarId, s.ownerId, text, zone, removeMissing = true, ErrorCode.SubscriptionIcsInvalid)
            .map(_.map(x => x._1 -> v))
      }
    } yield res).flatTap(r =>
      calendars.setSynced(s.calendarId, r.left.toOption, r.toOption.flatMap(_._2)) *>
        Metrics.count("skuaka.ics.subscription.syncs", "result" -> (if r.isRight then "ok" else "error"))
    ).map(_.map(_._1))

  /**
   * 購読の URL を確かめて読み、カレンダーを作って取り込む（読めなければ作らない）. 戻り値は作ったカレンダー.
   * 作る数の上限は呼び出し側（CalendarRoutes）で確かめる.
   */
  def subscribe(u: User, r: SubscribeReq): IO[Either[AppError, UUID]] =
    normalize(r.url) match {
      case Left(e) => IO.pure(Left(e))
      case Right(uri) =>
        fetch(uri).flatMap {
          case Left(e) => IO.pure(Left(e))
          case Right(Fetched(None, _)) => IO.pure(Left(AppError(ErrorCode.SubscriptionIcsInvalid)))
          case Right(Fetched(Some(text), v)) =>
            val zone = Time.zone(u.timezone).getOrElse(ZoneOffset.UTC)
            parse(text, zone, ErrorCode.SubscriptionIcsInvalid).flatMap {
              case Left(e) => IO.pure(Left(e))
              case Right(p) =>
                val name = r.name.map(_.trim).filter(_.nonEmpty).orElse(p.name).getOrElse(uri.getHost).take(100)
                val color = r.color.filter(c => Check.color(c).isRight).getOrElse(Palette.Default)
                for {
                  id <- calendars.createSubscribed(u.id, CalendarReq(name, color, ""), uri.toString)
                  res <- importText(id, u.id, text, zone, removeMissing = true, ErrorCode.SubscriptionIcsInvalid)
                  _ <- calendars.setSynced(id, res.left.toOption, v.filter(_ => res.isRight))
                } yield Right(id)
            }
        }
    }

  /** 「今すぐ読み直してよいか」（前に読んでから manualSyncGap の間は読まない. 外への通信と取り込みを繰り返させない）. */
  def canSyncNow(c: CalendarRow, now: Instant): Boolean =
    c.syncedAt.forall(at => !at.isAfter(now.minusSeconds(manualSyncGap.toSeconds)))

  /**
   * 時期の来た購読を読み直し続ける（5分ごとに見て、最後に読んでから syncEvery 経ったもの）.
   * 1件ずつ失敗を受け止める（壊れた購読が、同じ回のほかの人の購読を止めないように. 理由はその購読に残す）.
   */
  def loop: IO[Nothing] = {
    def one(s: Subscription): IO[Unit] = sync(s).void.handleErrorWith(e =>
      Log.report(ErrorCode.SubscriptionSyncFailed, s"${s.calendarId}: $e", e) *>
        calendars.setSynced(s.calendarId, Some(AppError(ErrorCode.SubscriptionSyncFailed))).attempt.void
    )
    val once = IO.realTimeInstant.flatMap(now => calendars.claimDue(now.minusSeconds(syncEvery.toSeconds), 20))
      .flatMap(_.traverse_(one)).handleErrorWith(e => Log.report(ErrorCode.SubscriptionSyncFailed, e.toString, e))
    (IO.sleep(1.minute) *> (once *> IO.sleep(5.minutes)).foreverM)
  }
}

/** 読んだ iCalendar（text が None なら前から変わっていない）と、次に読むときの ETag・Last-Modified. */
final case class Fetched(text: Option[String], validator: Option[String])

object CalendarImporter {

  /** 応答の ETag・Last-Modified（「etag:値」か「lm:値」. 次に読むときに条件付きの要求にする）. */
  def validator(res: Response[IO]): Option[String] =
    res.headers.get(org.typelevel.ci.CIString("ETag")).map(h => s"etag:${h.head.value}")
      .orElse(res.headers.get(org.typelevel.ci.CIString("Last-Modified")).map(h => s"lm:${h.head.value}"))
      .filter(_.length <= 500)

  /** 条件付きの要求のヘッダー（If-None-Match か If-Modified-Since）. */
  def conditional(validator: Option[String]): List[Header.ToRaw] = validator.toList.flatMap { v =>
    if v.startsWith("etag:") then List[Header.ToRaw]("If-None-Match" -> v.drop(5))
    else if v.startsWith("lm:") then List[Header.ToRaw]("If-Modified-Since" -> v.drop(3))
    else Nil
  }

  /** 1人が持てる購読の数. */
  val MaxSubscriptions = 20

  /** 「今すぐ読み直す」の間隔. */
  val ManualSyncGap: FiniteDuration = 2.minutes

  /** 宛先を断った理由. */
  def rejected(r: Rejected): AppError = r match {
    case Rejected.Internal(_) => AppError(ErrorCode.SubscriptionUrlNotPublic)
    case Rejected.Unresolvable(_) => AppError(ErrorCode.SubscriptionHostUnresolvable)
    case Rejected.InvalidUrl | Rejected.BadScheme => AppError(ErrorCode.SubscriptionUrlInvalid)
  }

  /**
   * 前の版が残した失敗の文（コードが無い行）を出す形にする. もっと前の版は「読めませんでした（例外の文）」の形で、
   * 接続先のホスト・IP を含み得るので、括弧の中が状態のコード（数字）でなければ落とす.
   */
  def legacyError(s: String): String = s match {
    case LegacyRead(inner) if !inner.forall(_.isDigit) => "読めませんでした"
    case _ => s
  }

  private val LegacyRead = "(?s)読めませんでした（(.*)）".r
}
