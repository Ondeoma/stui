package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.headers.`Content-Type`

/** 利用者が上げた画像（アイコン・カスタム絵文字）。 */
object Images {

  /** 受け付ける・そのまま返す画像の種類（SVG は受け付けない）。 */
  val types: Set[String] = sbirds.shared.ImageType.Raster

  /** 保存した画像の応答。種類が types に無ければ PNG として返す（nosniff・CSP・1日キャッシュ）。 */
  def response(contentType: String, bytes: fs2.Stream[IO, Byte], size: Long): Response[IO] = {
    val mt = MediaType.parse(contentType).toOption.filter(m => types(s"${m.mainType}/${m.subType}"))
      .getOrElse(MediaType.image.png)
    Response[IO](Status.Ok).withEntity(Entity.stream(bytes, Some(size))).putHeaders(
      `Content-Type`(mt),
      "X-Content-Type-Options" -> "nosniff",
      "Content-Security-Policy" -> "default-src 'none'",
      "Cache-Control" -> "private, max-age=86400"
    )
  }
}
