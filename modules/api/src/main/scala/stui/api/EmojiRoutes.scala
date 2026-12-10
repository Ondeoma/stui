package stui.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.storage.BlobStore
import stui.core.*
import stui.db.*
import stui.shared.*

import java.util.UUID

/** カスタム絵文字（一覧・登録・削除・画像）。 */
final class EmojiRoutes(emoji: EmojiStore,
                        blobs: Option[BlobStore],
                        val sessions: SessionAuth,
                        val access: ChannelAccess) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "emoji" => getEmojis(req)
    case req @ POST -> Root / "api" / "emoji" => postEmoji(req)
    case req @ DELETE -> Root / "api" / "emoji" / name => deleteEmoji(req, name)
    case req @ GET -> Root / "api" / "emoji" / name / "image" => getEmojiImage(req, name)
  }

  private def getEmojis(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => emoji.list.flatMap(Ok(_)))

  private def postEmoji(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      (blobs, param(req, "name").map(_.toLowerCase)) match {
        case (None, _) => err(ErrorCode.StorageNotConfigured, "画像の保存先（S3）が設定されていません")
        case (_, n) if !n.exists(_.matches("^[a-z0-9_+-]{2,32}$")) =>
          err(ErrorCode.EmojiNameInvalid)
        case (Some(store), Some(name)) =>
          withUpload(req, 512L * 1024)(up =>
            if !Images.types.contains(up.contentType) then err(ErrorCode.ImageTypeUnsupported)
            else {
              val key = s"emoji/$name-${UUID.randomUUID()}"
              store.put(key, up.path, up.contentType) *> emoji.create(name, key, up.contentType, s.user.id).flatMap {
                case true => Created(CustomEmojiDto(name, CustomEmoji.url(name), Some(s.user.name)))
                case false => store.delete(key).handleError(_ => ()) *>
                    err(ErrorCode.EmojiNameTaken, s"「:$name:」はすでにあります")
              }
            }
          )
        case _ => err(ErrorCode.EmojiNameRequired)
      }
    )

  private def deleteEmoji(req: Request[IO], name: String): IO[Response[IO]] =
    sessionOnly(req)(s =>
      emoji.find(name).flatMap {
        case None => err(ErrorCode.EmojiNotFound)
        case Some(e) if !e.createdBy.contains(s.user.id) && !s.isAdmin => err(ErrorCode.EmojiDeleteNotAllowed)
        case Some(e) => emoji.delete(name) *> blobs.traverse_(_.delete(e.s3Key).handleError(_ => ())) *> NoContent()
      }
    )

  private def getEmojiImage(req: Request[IO], name: String): IO[Response[IO]] =
    authed(req)(_ =>
      (emoji.find(name), IO.pure(blobs)).tupled.flatMap {
        case (Some(e), Some(store)) => store.get(e.s3Key).flatMap {
            case None => err(ErrorCode.ImageNotFound)
            case Some((meta, bytes)) => IO.pure(Images.response(e.contentType, bytes, meta.size))
          }
        case _ => err(ErrorCode.EmojiNotFound)
      }
    )
}
