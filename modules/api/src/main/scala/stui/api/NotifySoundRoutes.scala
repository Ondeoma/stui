package stui.api

import cats.effect.*
import cats.syntax.all.*
import fs2.io.file.Files
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.storage.BlobStore
import stui.core.*
import stui.db.*
import stui.shared.*

import java.util.UUID

/** 本人が登録した通知音（情報・登録・削除・中身）. 本人だけが扱える. */
final class NotifySoundRoutes(sounds: NotifySoundStore,
                              blobs: Option[BlobStore],
                              val sessions: SessionAuth,
                              val access: ChannelAccess) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" / "notify-sound" => getSound(req)
    case req @ POST -> Root / "api" / "me" / "notify-sound" => postSound(req)
    case req @ DELETE -> Root / "api" / "me" / "notify-sound" => deleteSound(req)
    case req @ GET -> Root / "api" / "me" / "notify-sound" / "file" => getFile(req)
  }

  private def dto(r: NotifySoundRow): NotifySoundDto = NotifySoundDto(r.fileName, NotifySound.url(r.id))

  private def getSound(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => sounds.find(s.user.id).flatMap(r => Ok(r.map(dto))))

  private def postSound(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      blobs match {
        case None => err(ErrorCode.StorageNotConfigured, "音声の保存先（S3）が設定されていません")
        case Some(store) =>
          withUpload(req, NotifySound.MaxBytes)(up =>
            Files[IO].readAll(up.path).take(AudioType.HeadBytes).compile.to(Array).map(AudioType.detect).flatMap {
              case None => err(ErrorCode.NotifySoundInvalid)
              case Some(ct) =>
                val id = UUID.randomUUID()
                val name = up.name.filterNot(_.isControl).trim.take(120)
                val row = NotifySoundRow(id, s"notify-sounds/${s.user.id}/$id", ct, if name.isEmpty then "音声" else name)
                store.put(row.s3Key, up.path, ct) *>
                  sounds.put(s.user.id, row).onError(_ => discard(Some(row.s3Key))).flatMap(discard) *>
                  Created(dto(row))
            }
          )
      }
    )

  private def deleteSound(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => sounds.delete(s.user.id).flatMap(discard) *> NoContent())

  /** 要らなくなった中身を消す（消せなくても続ける）. */
  private def discard(key: Option[String]): IO[Unit] =
    (key, blobs).tupled.traverse_((k, store) => store.delete(k).handleError(_ => ()))

  private def getFile(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      (sounds.find(s.user.id), IO.pure(blobs)).tupled.flatMap {
        case (Some(r), Some(store)) => store.get(r.s3Key).flatMap {
            case None => err(ErrorCode.NotifySoundNotFound)
            case Some((meta, bytes)) =>
              IO.pure(Response[IO](Status.Ok).withEntity(Entity.stream(bytes, Some(meta.size))).putHeaders(
                "Content-Type" -> r.contentType,
                "Content-Length" -> meta.size.toString,
                "Content-Disposition" -> sbirds.http.HttpParts.contentDisposition(r.fileName, false),
                "X-Content-Type-Options" -> "nosniff",
                "Content-Security-Policy" -> "sandbox",
                "Cache-Control" -> "private, max-age=86400"
              ))
          }
        case _ => err(ErrorCode.NotifySoundNotFound)
      }
    )
}
