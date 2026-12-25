package stui.api

import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import stui.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/** 返信で引用・既読の一覧・自分で決めるステータスと、それによるメールの止め方. DB を使う. */
class QuoteReadStatusSpec extends ApiDbSuite {

  import Method.*

  private final class Room(val e: ApiTestEnv,
                           val a: (String, UUID),
                           val b: (String, UUID),
                           val c: (String, UUID),
                           val id: String) {
    def as(u: (String, UUID), m: Method, path: String, body: Option[Json] = None): IO[(Status, Json)] =
      e.call(m, path, body, cookie = Some(u._1))
    def post(u: (String, UUID), text: String, more: (String, Json)*): IO[(Status, Json)] =
      as(u, POST, s"/api/channels/$id/messages", Some(Json.obj((("body" -> text.asJson) +: more)*)))

    /** 既読の位置（人 → seq）. */
    def reads(u: (String, UUID), root: Option[String] = None): IO[Map[UUID, Long]] =
      as(u, GET, s"/api/channels/$id/reads" + root.fold("")("?rootId=" + _)).map(_._2.as[List[ReaderDto]] match {
        case Right(rs) => rs.map(r => r.user.id -> r.seq).toMap
        case Left(x) => fail(x.toString)
      })
  }

  private def room(name: String): IO[Room] = {
    val e = new ApiTestEnv(xaFixture())
    val tag = UUID.randomUUID().toString.take(8)
    for {
      a <- e.login(s"書く人-$tag", admin = false)
      b <- e.login(s"読む人-$tag", admin = false)
      c <- e.login(s"外の人-$tag", admin = false)
      r <- e.call(
        POST,
        "/api/channels",
        Some(Json.obj("name" -> s"$name-$tag".asJson, "kind" -> "private".asJson, "memberIds" -> List(b._2).asJson)),
        cookie = Some(a._1)
      )
    } yield new Room(e, a, b, c, str(r._2, "id"))
  }

  private def str(j: Json, k: String): String = j.hcursor.get[String](k).fold(x => fail(s"$x: ${j.noSpaces}"), identity)
  private def seq(j: Json): Long = j.hcursor.get[Long]("seq").fold(x => fail(x.toString), identity)
  private def withDb(t: => IO[Unit]): IO[Unit] =
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定")) else t

  test("引用: 元の書き手と頭が付く. 元を消すと中身を出さない. ほかのチャンネル・消したものは引用できない") {
    withDb(for {
      r <- room("quote")
      other <- room("quote-other")
      m <- r.post(r.a, "**元の** 発言")
      q <- r.post(r.b, "返事", "quoteId" -> str(m._2, "id").asJson)
      _ = assertEquals(q._1.isSuccess, true, q._2.noSpaces)
      dto = q._2.hcursor.get[QuoteDto]("quote").toOption.get
      _ = assertEquals((dto.id.toString, dto.text, dto.deleted), (str(m._2, "id"), "元の 発言", false))
      _ = assert(dto.name.startsWith("書く人"), dto.name)
      // 見られないチャンネルのメッセージ
      o <- other.post(other.a, "よその発言")
      x <- r.post(r.b, "だめ", "quoteId" -> str(o._2, "id").asJson)
      _ = assertEquals((x._1, str(x._2, "code")), (Status.NotFound, "STUI-3012"))
      // 元を消す
      _ <- r.as(r.a, DELETE, s"/api/messages/${str(m._2, "id")}")
      g <- r.as(r.b, GET, s"/api/messages/${str(q._2, "id")}")
      gone = g._2.hcursor.get[QuoteDto]("quote").toOption.get
      _ = assertEquals((gone.name, gone.text, gone.deleted), ("", "", true))
      y <- r.post(r.b, "消したもの", "quoteId" -> str(m._2, "id").asJson)
      _ = assertEquals(y._1, Status.NotFound)
    } yield ())
  }

  test("一部だけの引用: 選んだところが付く. 元の本文に無い文字は付けない. 元を直して無くなったら出さない") {
    def excerpt(j: Json) = j.hcursor.get[QuoteDto]("quote").toOption.flatMap(_.excerpt)
    withDb(for {
      r <- room("excerpt")
      m <- r.post(r.a, "一行目です\n\n- **二つ目** の行\n- 三つ目")
      id = str(m._2, "id")
      q <- r.post(r.b, "ここ", "quoteId" -> id.asJson, "quoteText" -> "  二つ目 の行\n\n三つ目 ".asJson)
      _ = assertEquals(excerpt(q._2), Some("二つ目 の行\n三つ目"), q._2.noSpaces)
      x <- r.post(r.b, "うそ", "quoteId" -> id.asJson, "quoteText" -> "言っていないこと".asJson)
      _ = assertEquals((x._1.isSuccess, excerpt(x._2)), (true, None))
      _ <- r.as(r.a, PUT, s"/api/messages/$id", Some(Json.obj("body" -> "書き直し".asJson)))
      g <- r.as(r.b, GET, s"/api/messages/${str(q._2, "id")}")
      _ = assertEquals(
        (excerpt(g._2), g._2.hcursor.downField("quote").get[String]("text").toOption),
        (None, Some("書き直し"))
      )
    } yield ())
  }

  test("本文の中の引用: いくつでも入れられ、押せる元が付く. 元に無い文字・よそのチャンネルはふつうの引用になる. 元を消すと中身を出さない") {
    def para(t: String) =
      Json.obj(
        "type" -> "paragraph".asJson,
        "content" -> Json.arr(Json.obj("type" -> "text".asJson, "text" -> t.asJson))
      )
    val blank = Json.obj("type" -> "paragraph".asJson)
    def quote(id: String, t: String) = Json.obj(
      "type" -> "blockquote".asJson,
      "attrs" -> Json.obj("quote" -> id.asJson, "name" -> "なりすまし".asJson),
      "content" -> Json.arr(para(t))
    )
    def doc(ns: Json*) = Json.obj("type" -> "doc".asJson, "content" -> Json.arr(ns*))
    def html(j: Json) = str(j, "html")
    def quotes(j: Json) = j.hcursor.get[Option[List[QuoteDto]]]("quotes").toOption.flatten.getOrElse(Nil)
    withDb(for {
      r <- room("inline")
      other <- room("inline-other")
      m <- r.post(r.a, "一つ目の質問です\n\n二つ目の質問です")
      o <- other.post(other.a, "よその発言")
      id = str(m._2, "id")
      send = (body: Json) => r.as(r.b, POST, s"/api/channels/${r.id}/messages", Some(Json.obj("body" -> body)))
      q <- send(doc(quote(id, "一つ目"), blank, para("はい"), quote(id, "二つ目の質問"), para("いいえ"), quote(id, "三つ目"), blank))
      _ = assert(q._1.isSuccess, q._2.noSpaces)
      h = html(q._2)
      _ = assertEquals("data-quote=".r.findAllIn(h).size, 2, h)
      _ = assert(h.contains("<blockquote><p>三つ目</p></blockquote>"), h)
      _ = assert(h.contains("data-name=\"書く人") && !h.contains("なりすまし") && !h.contains("<p></p>"), h)
      _ = assertEquals(quotes(q._2).map(_.id.toString), List(id))
      // よそのチャンネルのメッセージにはつながない
      x <- send(doc(quote(str(o._2, "id"), "よその発言")))
      _ = assert(!html(x._2).contains("data-quote") && quotes(x._2).isEmpty, html(x._2))
      // 編集でも同じ
      e <- r.as(
        r.b,
        PUT,
        s"/api/messages/${str(q._2, "id")}",
        Some(Json.obj("body" -> doc(quote(id, "一つ目"), quote(id, "書き換えた"), para("直した"))))
      )
      _ = assertEquals("data-quote=".r.findAllIn(html(e._2)).size, 1, html(e._2))
      // 元を直して無くなったら元の頭を、消したら何も出さない
      _ <- r.as(r.a, PUT, s"/api/messages/$id", Some(Json.obj("body" -> "書き直し".asJson)))
      g <- r.as(r.b, GET, s"/api/messages/${str(q._2, "id")}")
      _ = assert(html(g._2).contains("<p>書き直し</p>") && !html(g._2).contains("一つ目"), html(g._2))
      _ <- r.as(r.a, DELETE, s"/api/messages/$id")
      d <- r.as(r.b, GET, s"/api/messages/${str(q._2, "id")}")
      _ = assert(html(d._2).contains("削除されました") && !d._2.noSpaces.contains("一つ目"), d._2.noSpaces)
      _ = assert(quotes(d._2).isEmpty)
    } yield ())
  }

  test("既読: 読むと進み、未読に戻しても戻らない. スレッドはフォローしていない人の分も残る. 参加していない人は見られない") {
    withDb(for {
      r <- room("reads")
      m <- r.post(r.a, "読んで")
      id = str(m._2, "id")
      r0 <- r.reads(r.a)
      _ = assert(r0(r.a._2) >= seq(m._2) && r0(r.b._2) < seq(m._2), r0.toString)
      _ <- r.as(r.b, POST, s"/api/channels/${r.id}/read", Some(Json.obj("seq" -> seq(m._2).asJson)))
      r1 <- r.reads(r.a)
      _ = assertEquals(r1(r.b._2), seq(m._2))
      _ <- r.as(r.b, POST, s"/api/channels/${r.id}/unread", Some(Json.obj("seq" -> seq(m._2).asJson)))
      r2 <- r.reads(r.a)
      _ = assertEquals(r2(r.b._2), seq(m._2))
      // まだ無い番号を送っても、先のメッセージまで既読にはならない
      _ <- r.as(r.b, POST, s"/api/channels/${r.id}/read", Some(Json.obj("seq" -> Long.MaxValue.asJson)))
      n <- r.post(r.a, "次")
      r3 <- r.reads(r.a)
      _ = assert(r3(r.b._2) < seq(n._2), r3.toString)
      // スレッド（読む人は書いていないので、フォローしていない）
      t <- r.post(r.a, "返信", "rootId" -> id.asJson)
      t0 <- r.reads(r.a, Some(id))
      _ = assertEquals(t0(r.b._2), 0L)
      _ <- r.as(r.b, POST, s"/api/messages/$id/thread-read")
      t1 <- r.reads(r.a, Some(id))
      _ = assertEquals(t1(r.b._2), seq(t._2))
      th <- r.as(r.b, GET, s"/api/messages/$id/thread")
      _ = assertEquals(th._2.hcursor.get[Boolean]("following").toOption, Some(false))
      out <- r.as(r.c, GET, s"/api/channels/${r.id}/reads")
      _ = assertEquals(out._1, Status.NotFound)
    } yield ())
  }

  test("既読: 進むと、参加している人の画面にだけ届く") {
    withDb(room("reads-sse").flatMap { r =>
      Resource.eval(EventFeed(r.e.messages, r.e.activity)).flatTap(_.presenceLoop(r.e.presence).background).use {
        feed =>
          val routes =
            new StreamRoutes(feed, r.e.channels, new stui.db.VoiceStore(xaFixture()), r.e.sess, r.e.access).routes
          def open(u: (String, UUID)) = for {
            lines <- Ref.of[IO, Vector[String]](Vector.empty)
            res <- routes.orNotFound.run(
              Request[IO](GET, Uri.unsafeFromString("/api/stream")).addCookie(r.e.api.cookieName, u._1)
            )
            f <- res.bodyText.through(fs2.text.lines).evalMap(l => lines.update(_ :+ l)).compile.drain.start
          } yield (lines, f)
          def got(l: Ref[IO, Vector[String]]) =
            l.get.map(_.count(x => x.startsWith("data: ") && x.contains(r.b._2.toString) && x.contains("\"seq\"")))
          for {
            m <- r.post(r.a, "届く")
            a <- open(r.a)
            c <- open(r.c)
            _ <- IO.sleep(700.millis)
            _ <- r.as(r.b, POST, s"/api/channels/${r.id}/read", Some(Json.obj("seq" -> seq(m._2).asJson)))
            _ <- (IO.sleep(100.millis) *> got(a._1)).iterateUntil(_ >= 1).timeout(10.seconds)
            _ <- IO.sleep(1200.millis)
            ns <- (got(a._1), got(c._1)).tupled
            _ = assertEquals(ns, (1, 0))
            _ <- a._2.cancel *> c._2.cancel
          } yield ()
      }
    })
  }

  test("ステータス: ミュートとひとことがほかの人に見え、オフラインに見せると消える. 期限を過ぎると戻る") {
    withDb(for {
      r <- room("status")
      _ <- r.e.presence.touch(List(r.b._2))
      put = (j: Json) => r.as(r.b, PUT, "/api/me/status", Some(j))
      see = r.as(r.a, GET, "/api/presence").map(_._2.as[PresenceDto].fold(x => fail(x.toString), identity))
      _ <- put(Json.obj("mode" -> "dnd".asJson, "emoji" -> "📅".asJson, "text" -> " 会議中 ".asJson))
      p1 <- see
      _ = assert(p1.online.contains(r.b._2) && p1.dnd.contains(r.b._2))
      _ = assertEquals(p1.statuses.find(_.userId == r.b._2), Some(UserStatusDto(r.b._2, "📅", "会議中")))
      _ <- put(Json.obj("mode" -> "offline".asJson))
      p2 <- see
      _ = assert(!p2.online.contains(r.b._2) && !p2.away.contains(r.b._2) && !p2.dnd.contains(r.b._2))
      _ = assert(!p2.statuses.exists(_.userId == r.b._2))
      past = java.time.Instant.now().minusSeconds(5)
      e <- put(Json.obj(
        "mode" -> "dnd".asJson,
        "modeUntil" -> past.asJson,
        "text" -> "済".asJson,
        "textUntil" -> past.asJson
      ))
      _ = assertEquals(e._2.as[MyStatusDto].toOption, Some(MyStatusDto()))
      p3 <- see
      _ = assert(p3.online.contains(r.b._2) && !p3.dnd.contains(r.b._2) && !p3.statuses.exists(_.userId == r.b._2))
      bad <- put(Json.obj("mode" -> "busy".asJson))
      _ = assertEquals((bad._1, str(bad._2, "code")), (Status.BadRequest, "STUI-1037"))
    } yield ())
  }

  test("メール: オフラインのときだけの設定なら画面を開いている間は控え、ミュート中はいつも控える") {
    withDb(for {
      r <- room("mail")
      u = r.b._2
      hold = r.e.activity.mailHold(u, PresenceFeed.OnlineSeconds)
      _ <- r.e.presence.touch(List(u))
      // 既定: 画面を開いていても控えない
      h0 <- hold
      _ = assertEquals(h0, (false, false))
      p <- r.as(r.b, PUT, "/api/me/push-prefs", Some(Json.obj("mailOffline" -> true.asJson)))
      // 入れなかった項目は変わらない
      _ = assertEquals(p._2.as[PushPrefsDto].toOption, Some(PushPrefsDto(true, true)))
      h1 <- hold
      _ = assertEquals(h1, (false, true))
      // 画面を閉じてしばらくたつ
      _ <- sql"update user_presence set seen_at = now() - interval '5 minutes' where user_id = $u".update.run
        .transact(xaFixture())
      h2 <- hold
      _ = assertEquals(h2, (false, false))
      _ <- r.as(r.b, PUT, "/api/me/status", Some(Json.obj("mode" -> "dnd".asJson)))
      h3 <- hold
      _ = assertEquals(h3, (true, false))
      quiet <- new stui.db.WorkHoursStore(xaFixture()).quietNow(u)
      _ = assertEquals(quiet, true)
    } yield ())
  }
}
