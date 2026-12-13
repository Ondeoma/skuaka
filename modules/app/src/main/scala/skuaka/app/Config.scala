package skuaka.app

import sbirds.http.Env.*
import sbirds.db.*
import cats.effect.*
import skuaka.api.*
import sbirds.auth.{OidcConfig, SecretBox}
import sbirds.links.LinkConfig
import sbirds.net.NetGuard

import scala.concurrent.duration.*

/** 設定は環境変数から読む. */
object Config {
  private def hostOf(url: String): Option[String] =
    scala.util.Try(java.net.URI.create(url).getHost).toOption.flatMap(Option(_)).map(_.toLowerCase)

  def load: IO[AppConfig] = IO.fromEither(
    (for {
      dbUrl <- required("DATABASE_URL")
      dbUser <- required("DATABASE_USER")
      dbPass <- required("DATABASE_PASSWORD")
      pub <- required("PUBLIC_URL").map(_.stripSuffix("/"))
      devLogin <- devLogin(pub)
      // 待ち受けるアドレス（BIND_HOST. 既定 0.0.0.0. 開発用のログインのときは 127.0.0.1）
      bind <- bindHost(devLogin)
      oidc <- (opt("OIDC_ISSUER"), opt("OIDC_CLIENT_ID"), opt("OIDC_CLIENT_SECRET")) match {
        case (Some(i), Some(c), Some(s)) =>
          Right(Some(OidcConfig(
            i,
            c,
            s,
            s"$pub/auth/callback",
            opt("OIDC_GROUPS_CLAIM").getOrElse("groups"),
            Some(list("OIDC_SCOPES")).filter(_.nonEmpty).getOrElse(List("openid", "profile", "email")),
            list("OIDC_ALLOWED_GROUPS").toSet
          )))
        // 開発用のログイン（手元かプレビューのときだけ. sbirds.http.Env.devLogin）
        case (None, None, None) if devLogin => Right(None)
        case _ => Left("OIDC_ISSUER・OIDC_CLIENT_ID・OIDC_CLIENT_SECRET を設定してください（開発中は DEV_LOGIN=true で省略できます）")
      }
      // 兄弟のサービス（skaka: Web 会議・stui: チャット）: URL・CLIENT_ID・CLIENT_SECRET が3つ揃ったときだけ
      skaka <- LinkConfig.fromEnv("SKAKA", "skaka", "read write", opt)
      stui <- LinkConfig.fromEnv("STUI", "stui", "read write", opt)
      rate <- sbirds.http.RateLimitConfig.fromEnv()
      // 秘密の値（連携のトークン・通知先の URL と署名の鍵・公開リンクの値・購読の URL）を暗号化する鍵（32 文字以上）.
      // 開発用のログインのときだけ省ける（起動のたびに作る鍵を使う. skaka・stui と連携するときは省けない）
      secret <- opt("APP_SECRET") match {
        case Some(s) => SecretBox.checkSecret(s).map(Some(_))
        case None if !devLogin => Left("APP_SECRET（32 文字以上の乱数. 秘密の値を暗号化する鍵）を設定してください")
        case None if skaka.isDefined || stui.isDefined =>
          Left("skaka・stui と連携するには APP_SECRET（32 文字以上の乱数）を設定してください")
        case None => Right(None)
      }
      // カレンダーの通知先（Webhook・stui の受信 Webhook）に送ってよい内部のアドレス（CIDR・IP・ホスト名）.
      // stui（STUI_URL・STUI_INTERNAL_URL）のホストは書かなくても許す
      hookPolicy <- NetGuard.Policy.allowList(
        list("WEBHOOK_ALLOW_INTERNAL") ++ stui.toList.flatMap(c => List(c.url, c.internalUrl)).flatMap(hostOf)
      ).left.map(e => s"WEBHOOK_ALLOW_INTERNAL: $e")
      // 購読の URL に許す内部のアドレス. ICS_ALLOW_PRIVATE_URLS=true は社内のネットワーク（プライベートな IP）だけを許し、
      // loopback・リンクローカル（クラウドのメタデータ）は許さない. 手元の URL は ICS_ALLOW_INTERNAL に書く（開発用）
      icsPolicy <- NetGuard.Policy.allowList(
        list("ICS_ALLOW_INTERNAL"),
        if enabled("ICS_ALLOW_PRIVATE_URLS") then NetGuard.Allow.Private else NetGuard.Allow.PublicOnly
      ).left.map(e => s"ICS_ALLOW_INTERNAL: $e")
      // OAUTH_CLIENTS: 認可を求める兄弟のサービス（scopes は省くと read だけ. 形は sbirds.oauth.OAuthClient.parse）
      clients <- sbirds.oauth.OAuthClient.fromEnv()
    } yield AppConfig(
      port = int("HTTP_PORT").getOrElse(8080),
      bindHost = bind,
      db = DbConfig(dbUrl, dbUser, dbPass, int("DATABASE_POOL_SIZE").getOrElse(10)),
      oidc = oidc,
      api = ApiConfig(
        cookieSecure = pub.startsWith("https://"),
        publicUrl = pub,
        sessionTtl = int("SESSION_DAYS").getOrElse(14).days,
        devLogin = devLogin,
        rateLimit =
          rate,
        oauthClients = clients,
        // 管理者（会議室・備品を登録する人）: IdP のグループ（OIDC_GROUPS_CLAIM）のどれかに入っている人
        adminGroups = list("ADMIN_GROUPS").toSet,
        // API トークン・連携のトークンを使えるのは、持ち主がこの日数のあいだにログインしているときだけ（0 で確かめない）
        tokenLoginDays = int("API_TOKEN_LOGIN_DAYS").filter(_ >= 0).getOrElse(90)
      ),
      staticDir = opt("STATIC_DIR"),
      skaka = skaka,
      stui = stui,
      appSecret = secret,
      appSecretPrevious = SecretBox.previous(opt("APP_SECRET_PREVIOUS")),
      hookPolicy = hookPolicy,
      webhookAllowHttp = enabled("WEBHOOK_ALLOW_HTTP"),
      icsSyncMinutes = int("ICS_SYNC_MINUTES").filter(_ >= 5).getOrElse(60),
      icsPolicy = icsPolicy
    )).left.map(new IllegalArgumentException(_))
  )
}
