package skuaka.api

import cats.effect.*
import doobie.Transactor
import sbirds.auth.SecretBox
import sbirds.db.JobLock
import sbirds.http.SecretRewrap

/**
 * 起動のときに裏で 1 回動かす、保存した秘密の値の整理（SecretRewrap. JobLock で 1 台だけ）:
 *  1. 前の版の平文の列を暗号文の列（公開リンクの値はハッシュの列も）に移し、平文の列を null にする（plains）
 *  2. 前の形式（v1）・前の鍵（APP_SECRET_PREVIOUS）の暗号文を、今の鍵の v2 に書き直す（columns と plains の暗号文の列）
 * 文脈は「表.暗号文の列:id」（Secrets と同じ. integration_token は lib の LinkClient のもの）.
 */
object SecretJobs {

  /** 暗号文の列（plains に入れた列のほか）. */
  val columns: List[SecretRewrap.Column] = List(SecretRewrap.IntegrationToken)

  /** 前の版の平文の列. */
  val plains: List[SecretRewrap.Plain] = List(
    SecretRewrap.Plain("calendar_hook", "secret", "secret_enc"),
    SecretRewrap.Plain("calendar_hook", "url", "url_enc"),
    SecretRewrap.Plain("calendar", "public_token", "public_token_enc", hash = Some("public_token_hash")),
    SecretRewrap.Plain("calendar", "source_url", "source_url_enc")
  )

  def run(xa: Transactor[IO], lock: JobLock, box: SecretBox): IO[Unit] =
    SecretRewrap.run(xa, lock, box)(columns, plains)
}
