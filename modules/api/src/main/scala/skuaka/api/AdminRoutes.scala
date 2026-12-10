package skuaka.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skuaka.core.ErrorCode
import skuaka.db.*
import skuaka.shared.*

import java.util.UUID

/**
 * 利用者の管理（管理者だけ. 画面のセッションからだけ）. IdP で外した人を skuaka でもすぐ止めるため、利用者を無効にする・戻す.
 * 無効にすると、セッション・API トークン・連携のトークン・プッシュ通知の端末を消し、その人が設定した通知先を止める.
 */
final class AdminRoutes(users: UserStore, val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "admin" / "users" => getAdminUsers(req)
    case req @ PUT -> Root / "api" / "admin" / "users" / UuidVar(id) / "disabled" => putAdminUserDisabled(req, id)
  }

  // 利用者の一覧（q で名前・メールを絞る. 無効にした人も出す）
  private def getAdminUsers(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => users.adminList(param(req, "q").getOrElse(""), 200).flatMap(Ok(_)))

  private def putAdminUserDisabled(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(u =>
      body[UserDisabledReq](req) { r =>
        if r.disabled && id == u.id then err(ErrorCode.DisableSelf)
        else
          users.setDisabled(id, r.disabled).ifM(
            sbirds.observe.Log.println(s"[skuaka] 利用者 $id を${if r.disabled then "無効にしました" else "戻しました"}（${u.id}）") *>
              users.adminList("", 1, Some(id)).flatMap(xs => xs.headOption.fold(err(ErrorCode.UserNotFound))(Ok(_))),
            err(ErrorCode.UserNotFound)
          )
      }
    )
}
