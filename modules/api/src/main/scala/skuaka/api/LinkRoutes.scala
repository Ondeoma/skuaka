package skuaka.api

import sbirds.links.{LinkClient, LinkSite}
import sbirds.shared.SafePath
import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skuaka.shared.*
import skuaka.core.ErrorCode

import java.util.UUID

/**
 * 兄弟のサービス（skaka: Web 会議・stui: チャット）との連携の開始・戻り・やめる・状態（/api/integrations/{サービス}/…）.
 * 始める・戻り・やめるは sbirds.links の LinkRoutes. links は設定されている連携先. known は設定されていなくても状態を返す連携先（画面が「設定されていない」と分かるように）.
 */
final class LinkRoutes(links: List[LinkClient],
                       val sessions: SessionAuth,
                       cfg: ApiConfig,
                       known: Set[String] = LinkRoutes.Known) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "integrations" / p if known(p) => getIntegration(req, p)
  } <+> new sbirds.links.LinkRoutes(site, known).routes

  /** 連携の入口のうち skuaka で決めること（画面の利用者だけ・戻り先は同じサイトのパス）. */
  private object site extends LinkSite {

    // 連携を始めた利用者の IdP の sub（相手に login_hint で渡し、トークンの持ち主と照らす）
    def subOf(uid: UUID): IO[Option[String]] = links.headOption.fold(IO.pure(Option.empty[String]))(_.store.subOf(uid))
    def publicUrl: String = cfg.publicUrl
    def link(p: String): Option[LinkClient] = find(p)
    def withUser(req: Request[IO])(f: UUID => IO[Response[IO]]): IO[Response[IO]] = interactive(req)(u => f(u.id))
    def notConfigured(p: String): IO[Response[IO]] = err(p match {
      case "skaka" => ErrorCode.SkakaNotConfigured
      case "stui" => ErrorCode.StuiNotConfigured
      case _ => ErrorCode.LinkUnknown
    })
    override def allowBack(to: String): Boolean = SafePath.isStrict(to.trim)
  }

  private def getIntegration(req: Request[IO], p: String): IO[Response[IO]] =
    authed(req)(u =>
      find(p).fold(Ok(LinkStatusDto(false, false, None)))(l =>
        l.connected(u.id).flatMap(c => Ok(LinkStatusDto(true, c, Some(l.cfg.url))))
      )
    )

  private def find(p: String): Option[LinkClient] = links.find(_.provider == p)
}

object LinkRoutes {

  /** 連携できるサービス. */
  val Known: Set[String] = Set("skaka", "stui")
}
