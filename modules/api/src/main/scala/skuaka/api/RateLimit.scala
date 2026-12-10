package skuaka.api

import cats.effect.*
import org.http4s.*
import sbirds.http.RateLimit.Path
import sbirds.http.RateLimitConfig
import skuaka.core.ErrorCode

import scala.concurrent.duration.FiniteDuration

/**
 * skuaka の数え方（どの入口をどのカウンタで数えるか）.
 * 共通の数え方（/auth/…・/oauth/authorize は auth、/oauth/token・/oauth/revoke・/api/public/… は public の枠）は
 * sbirds-lib の RateLimit.standard. ここでは、skuaka だけの違いを決める.
 * 公開のカレンダーの購読（/ics/…）を、public の枠で数える.
 * ログインした人の重い操作（外へ読みに行く購読・iCalendar の取り込み・IdP に問い合わせる利用者の検索）にも枠を設ける.
 */
object RateLimit {

  def apply(routes: HttpRoutes[IO],
            cfg: RateLimitConfig,
            clock: IO[FiniteDuration] = IO.realTime): HttpRoutes[IO] =
    sbirds.http.RateLimit.standard(routes, cfg, ErrorCode.TooManyRequests, clock) { b =>
      val heavy = b.counter(RateLimit.HeavyPerMinute)
      val users = b.counter(RateLimit.UserSearchPerMinute)
      {
        case Path("ics" :: _) => b.public
        case Path("api" :: "calendars" :: "subscribe" :: Nil) | Path("api" :: "calendars" :: _ :: "import" :: Nil) =>
          heavy
        case Path("api" :: "users" :: Nil) => users
      }
    }

  /** 購読・取り込み（IP ごと. 1分あたり）. */
  val HeavyPerMinute = 20

  /** 利用者の検索（入力のたびに呼ばれる. IP ごと. 1分あたり）. */
  val UserSearchPerMinute = 120
}
