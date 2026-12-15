package stui.api

import cats.effect.*
import org.http4s.*

/** 利用者が上げた画像（アイコン・カスタム絵文字）。 */
object Images {

  /** 保存した画像の応答。種類が PNG・JPEG・GIF・WebP でなければ PNG として返す（nosniff・CSP・1日キャッシュ）。 */
  def response(contentType: String, bytes: fs2.Stream[IO, Byte], size: Long): Response[IO] =
    sbirds.http.HttpParts.imageStream(contentType, bytes, size, csp = Some("default-src 'none'"))
}
