package stui.api

import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.Crypto
import stui.auth.ApiKeys
import stui.db.*
import stui.shared.*

import java.util.UUID

/**
 * 権限まわりの確かめ（連携のトークンの範囲・外された人のボイス・メールの通知の停止・表示名・送信の Webhook の片付け）。
 * DB を使う。TEST_DATABASE_URL がなければ飛ばす。
 */
class SecuritySpec extends ApiDbSuite {

  private def str(j: Json, path: String*): String =
    path.foldLeft(j.hcursor: io.circe.ACursor)(_.downField(_)).as[String].getOrElse("")

  private def skip = IO(assume(false, "TEST_DATABASE_URL が未設定"))

  /** 本人のチャンネルを作る（kind は public / private）。 */
  private def channel(e: ApiTestEnv, cookie: String, name: String, kind: String): IO[String] =
    e.call(
      Method.POST,
      "/api/channels",
      Some(Json.obj("name" -> name.asJson, "kind" -> kind.asJson, "memberIds" -> Json.arr())),
      cookie = Some(cookie)
    ).map(r => str(r._2, "id"))

  /** OAuth の連携で発行するのと同じキーを作る。 */
  private def oauthKey(e: ApiTestEnv, uid: UUID, scopes: List[String]): IO[String] = {
    val (key, prefix) = ApiKeys.generate()
    new sbirds.oauth.OAuthKeyStore(xaFixture()).replaceKey(uid, "skea", "skea 連携", prefix, Crypto.sha256(key), scopes)
      .flatMap(id => e.users.expireKeyAfterIdle(id, java.time.Instant.now())).as(key)
  }

  test("連携のトークンは連携向けの API だけ使える（chat スコープなら本人と同じ範囲）。期限が付く") {
    if cfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      for {
        l <- e.login(s"連携-$tag", admin = false)
        (cookie, uid) = l
        ch <- channel(e, cookie, s"oauth-$tag", "private")
        limited <- oauthKey(e, uid, List("read", "write"))
        r <- call(GET, "/api/me", key = Some(limited))
        _ = assertEquals(r._1, Status.Ok)
        r <- call(GET, "/api/channels", key = Some(limited))
        _ = assertEquals(r._1, Status.Ok)
        // 本文・検索・MCP は読めない
        r <- call(GET, s"/api/channels/$ch/messages", key = Some(limited))
        _ = assertEquals(r._1, Status.Forbidden, r._2.noSpaces)
        r <- call(GET, "/api/users", key = Some(limited))
        _ = assertEquals(r._1, Status.Forbidden)
        r <- call(POST, "/api/channels", Some(Json.obj("name" -> s"x-$tag".asJson)), key = Some(limited))
        _ = assertEquals(r._1, Status.Forbidden)
        _ = assertEquals(str(r._2, "code"), "STUI-1034")
        // 通知の入口は通す（このテストの設定には連携のクライアントが無いので、その先で STUI-5201 になる）
        r <- call(
          POST,
          "/api/apps/notify",
          Some(Json.obj("title" -> "題".asJson, "text" -> "本文".asJson)),
          key = Some(limited)
        )
        _ = assertEquals(str(r._2, "code"), "STUI-5201", r._2.noSpaces)
        // chat を許したクライアントのトークンは本人と同じ範囲
        full <- oauthKey(e, uid, List("read", "write", "chat"))
        r <- call(GET, s"/api/channels/$ch/messages", key = Some(full))
        _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
        exp <- sql"select expires_at from api_key where user_id = $uid and oauth_client = 'skea' and revoked_at is null"
          .query[Option[java.time.Instant]].unique.transact(xaFixture())
        _ = assert(exp.isDefined)
      } yield ()
    }
  }

  test("非公開チャンネルから外された人は、ボイスからも外れ、状態の更新・取り決めの受け渡しもできない") {
    if cfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val voice = new VoiceStore(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      for {
        la <- e.login(s"管理する人-$tag", admin = false)
        lb <- e.login(s"外される人-$tag", admin = false)
        (a, aId) = la
        (_, bId) = lb
        ch <- channel(e, a, s"voice-$tag", "private")
        cid = UUID.fromString(ch)
        _ <- call(POST, s"/api/channels/$ch/members", Some(Json.obj("userIds" -> List(bId).asJson)), cookie = Some(a))
        ca = UUID.randomUUID()
        cb = UUID.randomUUID()
        _ <- voice.join(ca, cid, aId, false, false)
        _ <- voice.join(cb, cid, bId, false, false)
        r <- call(DELETE, s"/api/channels/$ch/members/$bId", cookie = Some(a))
        _ = assertEquals(r._1, Status.NoContent, r._2.noSpaces)
        room <- voice.room(cid)
        _ = assertEquals(room.members.map(_.user.id), List(aId))
        ok <- voice.update(cb, bId, false, false, false)
        _ = assert(!ok)
        sent <- voice.signal(cb, ca, "{}")
        _ = assert(!sent)
      } yield ()
    }
  }

  test("種類ごとにメールを止めると、その種類の通知のメールは送らない") {
    if cfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      for {
        l <- e.login(s"メール-$tag", admin = false)
        uid = l._2
        _ <-
          sql"update app_user set email = ${s"mail-$tag@example.com"} where id = $uid".update.run.transact(xaFixture())
        _ <- e.users.setNotifyPrefs(uid, List(NotifyPrefDto("mention", false)))
        stopped <- e.activity.notify(uid, "mention", None, None, None, "題", "本文")
        other <- e.activity.notify(uid, "dm", None, None, None, "題", "本文")
        a <- e.activity.mailTarget(uid, Some(stopped))
        b <- e.activity.mailTarget(uid, Some(other))
      } yield {
        assertEquals(a, None)
        assertEquals(b.map(_._1), Some(s"mail-$tag@example.com"))
      }
    }
  }

  test("表示名は 60 文字まで・改行なし") {
    if cfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      for {
        l <- e.login(s"名前-$tag", admin = false)
        c = Some(l._1)
        r <- call(PATCH, "/api/me", Some(Json.obj("name" -> ("あ" * 61).asJson)), cookie = c)
        _ = assertEquals(r._1, Status.BadRequest)
        r <- call(PATCH, "/api/me", Some(Json.obj("name" -> "一行目\n二行目".asJson)), cookie = c)
        _ = assertEquals(r._1, Status.BadRequest)
        r <- call(PATCH, "/api/me", Some(Json.obj("name" -> s" 新しい名前-$tag ".asJson)), cookie = c)
        _ = assertEquals(r._1, Status.NoContent)
        u <- e.users.find(l._2)
        _ = assertEquals(u.map(_.name), Some(s"新しい名前-$tag"))
      } yield ()
    }
  }

  test("宛先が内部を指すようになった送信の Webhook も、消せる") {
    if cfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      for {
        l <- e.login(s"管理者-$tag", admin = true)
        id <- new HookStore(xaFixture()).createOutgoing(
          OutgoingHookReq(None, s"hook-$tag", "https://127.0.0.1/hook", List("message.created"), Nil, true),
          "secret",
          l._2
        )
        r <- call(GET, s"/api/hooks/outgoing/$id/deliveries", cookie = Some(l._1))
        _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
        r <- call(DELETE, s"/api/hooks/outgoing/$id", cookie = Some(l._1))
        _ = assertEquals(r._1, Status.NoContent, r._2.noSpaces)
      } yield ()
    }
  }
}
