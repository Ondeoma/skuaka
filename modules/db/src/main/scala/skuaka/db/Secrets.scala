package skuaka.db

import sbirds.auth.SecretBox

/**
 * 秘密の値の列（`<列>_enc`. SecretBox の v2）の暗号化と読み方.
 * 文脈は `SecretBox.context(表, <列>_enc, 行の id)` で、起動のときの移し替え・書き直し（SecretRewrap）と同じ形.
 * 起動のときに平文の列から移すまでは、`<列>_enc` が空なら平文の列の値を使う（`SecretBox.reveal`）.
 * 値で引く秘密（公開リンクの値）のハッシュは `SecretBox.hash`.
 */
final class Secrets(val box: SecretBox) {

  def seal(table: String, column: String, id: Any)(plain: String): String =
    box.encrypt(plain, SecretBox.context(table, column, id))

  /** 空の値は持たない（None）. */
  def sealOpt(table: String, column: String, id: Any)(plain: String): Option[String] =
    Option(plain).filter(_.nonEmpty).map(seal(table, column, id))

  /** 開く. enc があればそれを（開けなければ None）、なければ移す前の平文の値. */
  def open(table: String, column: String, id: Any)(enc: Option[String], plain: Option[String]): Option[String] =
    box.reveal(enc, plain.filter(_.nonEmpty), SecretBox.context(table, column, id))
}
