package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.multipart.*
import org.typelevel.ci.CIString
import sbirds.storage.MemoryBlobStore
import stui.core.AudioType
import stui.shared.*

import java.util.UUID

/** 通知音の登録（本人だけ・音声だけ・差し替えると前の中身を消す）. DB を使う. */
class NotifySoundSpec extends ApiDbSuite {

  private val wav = "RIFF0000WAVEfmt ".getBytes("US-ASCII")
  private val ogg = "OggS000000000000".getBytes("US-ASCII")

  test("音声の種類は先頭のバイトで決める") {
    def bytes(xs: Int*) = xs.map(_.toByte).toArray
    assertEquals(AudioType.detect(wav), Some("audio/wav"))
    assertEquals(AudioType.detect(ogg), Some("audio/ogg"))
    assertEquals(AudioType.detect("ID3xxxxxxxxx".getBytes), Some("audio/mpeg"))
    assertEquals(AudioType.detect(bytes(0xff, 0xfb, 0x90, 0)), Some("audio/mpeg"))
    assertEquals(AudioType.detect(bytes(0xff, 0xf1, 0x50, 0)), Some("audio/aac"))
    assertEquals(AudioType.detect("0000ftypM4A ".getBytes), Some("audio/mp4"))
    assertEquals(AudioType.detect("<html><script>".getBytes), None)
    assertEquals(AudioType.detect(bytes(0xff)), None)
    assertEquals(AudioType.detect(Array.empty), None)
  }

  test("登録・差し替え・削除. 本人だけが読める") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val blobs = new MemoryBlobStore
      val e = new ApiTestEnv(xaFixture(), blobs = Some(blobs))
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      val path = "/api/me/notify-sound"
      def info(c: String) = call(GET, path, cookie = Some(c)).map(_._2.as[Option[NotifySoundDto]].toOption.get)
      def post(c: String, name: String, data: Array[Byte]): IO[Status] =
        Multiparts.forSync[IO].flatMap(_.multipart(Vector(Part.fileData[IO](
          "file",
          name,
          Entity.stream(fs2.Stream.emits(data.toIndexedSeq).covary[IO]),
          Header.Raw(CIString("Content-Type"), "audio/wav")
        )))).flatMap(m =>
          e.app.run(Request[IO](POST, Uri.unsafeFromString(path)).withEntity(m).putHeaders(m.headers)
            .addCookie(e.api.cookieName, c)).map(_.status)
        )
      def file(c: String): IO[(Status, Option[String], Array[Byte])] =
        e.app.run(Request[IO](GET, Uri.unsafeFromString(path + "/file")).addCookie(e.api.cookieName, c)).flatMap(r =>
          r.body.compile.to(Array).map(b => (r.status, r.headers.get(CIString("Content-Type")).map(_.head.value), b))
        )
      for {
        a <- e.login(s"音-$tag", admin = false).map(_._1)
        b <- e.login(s"音2-$tag", admin = false).map(_._1)
        _ <- assertIO(info(a), None)
        // 中身が音声でないもの・大きすぎるものは断る
        _ <- assertIO(post(a, "x.wav", "<html></html>  ".getBytes), Status.BadRequest)
        _ <- assertIO(post(a, "big.wav", wav ++ new Array[Byte](NotifySound.MaxBytes.toInt)).map(_.isSuccess), false)
        _ = assertEquals(blobs.keys, Nil)
        _ <- assertIO(post(a, "a.wav", wav), Status.Created)
        first <- info(a)
        _ = assertEquals(first.map(_.name), Some("a.wav"))
        f <- file(a)
        _ = assertEquals((f._1, f._2, f._3.toList), (Status.Ok, Some("audio/wav"), wav.toList))
        // 差し替えると URL が変わり、前の中身は残らない
        _ <- assertIO(post(a, "b.ogg", ogg), Status.Created)
        second <- info(a)
        _ = assertEquals(second.map(_.name), Some("b.ogg"))
        _ = assertNotEquals(second.map(_.url), first.map(_.url))
        _ = assertEquals(blobs.keys.size, 1)
        // ほかの人には無い. ログインしていなければ読めない
        _ <- assertIO(info(b), None)
        _ <- assertIO(file(b).map(_._1), Status.NotFound)
        _ <- assertIO(call(GET, path).map(_._1), Status.Unauthorized)
        _ <- assertIO(call(DELETE, path, cookie = Some(a)).map(_._1), Status.NoContent)
        _ <- assertIO(info(a), None)
        _ = assertEquals(blobs.keys, Nil)
      } yield ()
    }
  }
}
