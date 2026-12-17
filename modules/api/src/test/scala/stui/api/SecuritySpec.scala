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

  test("セッションには ID トークンではなく要る項目だけを持つ・前の版が持った ID トークンでもアプリの一覧が読める") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val xa = xaFixture()
      val b64 = (s: String) => java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes("UTF-8"))
      val payload = Json.obj(
        "iss" -> "https://idp.example".asJson,
        "aud" -> "stui".asJson,
        "sub" -> "u1".asJson,
        "email" -> "u1@example.com".asJson,
        "name" -> "項目の人".asJson,
        "sbirds_apps" -> Json.obj("skuaka" -> "予定".asJson)
      )
      val jwt = s"${b64("""{"alg":"RS256"}""")}.${b64(payload.noSpaces)}.sig"
      val tag = UUID.randomUUID().toString.take(8)
      for {
        l <- e.login(s"項目-$tag", admin = false)
        u <- e.users.find(l._2).map(_.get)
        claims = sbirds.auth.LoginResult(sbirds.auth.Identity("u1", None, "項目の人", Nil), jwt).sessionClaims
        ck <- e.sess.issue(u, Some(claims))
        hash = Crypto.sha256(ck.content)
        cr = Request[IO](Method.GET, Uri.unsafeFromString("/api/me")).addCookie(e.api.cookieName, ck.content)
        stored <- sql"select sso_claims from session where token_hash = $hash".query[Option[String]].unique.transact(xa)
        keys = stored.flatMap(io.circe.parser.parse(_).toOption).flatMap(_.asObject).map(_.keys.toSet)
        _ = assertEquals(keys, Some(Set("iss", "aud", "sub", "sbirds_apps")))
        _ = assert(!stored.exists(s => s.contains("email") || s.contains(".sig")), stored)
        names <- e.sess.appNames(cr)
        _ = assertEquals(names.get("skuaka"), Some("予定"))
        _ = assertEquals(names.get("_sso:aud"), Some("stui"))
        // 前の版のセッション（ID トークンそのもの）でも同じに読める
        _ <- sql"update session set sso_claims = $jwt where token_hash = $hash".update.run.transact(xa)
        old <- e.sess.appNames(cr)
        _ = assertEquals(old, names)
        // ログアウトでセッションが消える
        _ <- e.sess.revoke(cr)
        left <- sql"select count(*) from session where token_hash = $hash".query[Long].unique.transact(xa)
        _ = assertEquals(left, 0L)
      } yield ()
    }
  }

  test("連携のトークンは連携向けの API だけ使える（chat スコープなら本人と同じ範囲）。期限が付く") {
    if dbCfg.isEmpty then skip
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
    if dbCfg.isEmpty then skip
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
    if dbCfg.isEmpty then skip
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
    if dbCfg.isEmpty then skip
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
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      for {
        l <- e.login(s"管理者-$tag", admin = true)
        id <- new HookStore(xaFixture(), TestBox.box).createOutgoing(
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

  /** 前の形（v1: AAD なし、鍵は SHA-256(salt + APP_SECRET)）の暗号文. */
  private def legacyV1(plain: String): String = {
    val key =
      java.security.MessageDigest.getInstance("SHA-256").digest(("stui-secret-box:" + TestBox.secret).getBytes("UTF-8"))
    val iv = Array.fill[Byte](12)(3)
    val c = javax.crypto.Cipher.getInstance("AES/GCM/NoPadding")
    c.init(
      javax.crypto.Cipher.ENCRYPT_MODE,
      new javax.crypto.spec.SecretKeySpec(key, "AES"),
      new javax.crypto.spec.GCMParameterSpec(128, iv)
    )
    "v1:" + java.util.Base64.getEncoder.encodeToString(iv ++ c.doFinal(plain.getBytes("UTF-8")))
  }

  test("送信の Webhook の署名の鍵: DB には暗号文だけ. 作ったとき・作り直したときだけ返す. 平文・v1 は起動のときに v2 に移す") {
    if dbCfg.isEmpty then skip
    else {
      val xa = xaFixture()
      val e = new ApiTestEnv(xa, webhookAllowPrivate = true)
      val hooks = new HookStore(xa, TestBox.box)
      val box = TestBox.box
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      def ctx(id: UUID) = sbirds.auth.SecretBox.context("outgoing_webhook", "secret_enc", id)
      def isV2(v: Option[String]) = v.exists(_.startsWith(box.currentPrefix))
      def row(id: UUID): IO[(Option[String], Option[String])] =
        sql"select secret, secret_enc from outgoing_webhook where id = $id".query[(
          Option[String],
          Option[String]
        )].unique
          .transact(xa)
      def req(name: String) =
        Some(OutgoingHookReq(None, name, "https://127.0.0.1/hook", List("message.created"), Nil, true).asJson)
      for {
        l <- e.login(s"管理者-$tag", admin = true)
        r <- call(POST, "/api/hooks/outgoing", req(s"enc-$tag"), cookie = Some(l._1))
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        created = r._2.as[List[OutgoingHookDto]].getOrElse(fail(r._2.noSpaces))
        h = created.find(_.name == s"enc-$tag").getOrElse(fail("no hook"))
        // 作ったものにだけ署名の鍵を返す
        _ = assert(h.secret.length >= 24, h)
        _ = assertEquals(created.filter(_.id != h.id).map(_.secret).filter(_.nonEmpty), Nil)
        listed <- call(GET, "/api/hooks/outgoing", cookie = Some(l._1))
        _ = assertEquals(listed._2.as[List[OutgoingHookDto]].map(_.map(_.secret).filter(_.nonEmpty)), Right(Nil))
        // DB には暗号文（v2）だけ
        r1 <- row(h.id)
        _ = assert(r1._1.isEmpty && isV2(r1._2), r1)
        _ = assertEquals(r1._2.flatMap(box.decrypt(_, ctx(h.id))), Some(h.secret))
        // 作り直すと、その応答でだけ新しい鍵を返す
        re <- call(POST, s"/api/hooks/outgoing/${h.id}/secret", cookie = Some(l._1))
        _ = assertEquals(re._1, Status.Ok, re._2.noSpaces)
        fresh = re._2.as[List[OutgoingHookDto]].toOption.flatMap(_.find(_.id == h.id)).map(_.secret).getOrElse("")
        _ = assert(fresh.length >= 24 && fresh != h.secret, re._2.noSpaces)
        r2 <- row(h.id)
        _ = assertEquals(r2._2.flatMap(box.decrypt(_, ctx(h.id))), Some(fresh))
        // 前の形: 平文の列と v1 の暗号文. 起動のときの処理で v2 に移す
        plain <-
          hooks.createOutgoing(OutgoingHookReq(None, s"plain-$tag", "https://127.0.0.1/p", Nil, Nil, true), "x", l._2)
        _ <-
          sql"update outgoing_webhook set secret = 'legacy-plain', secret_enc = null where id = $plain".update.run.transact(
            xa
          )
        v1 <- hooks.createOutgoing(OutgoingHookReq(None, s"v1-$tag", "https://127.0.0.1/v", Nil, Nil, true), "x", l._2)
        _ <-
          sql"update outgoing_webhook set secret_enc = ${legacyV1("legacy-v1")} where id = $v1".update.run.transact(xa)
        _ <- sql"""insert into integration_token (user_id, provider, token_enc) values (${l._2}, 'skea', ${legacyV1(
            "old-token"
          )})
                   on conflict (user_id, provider) do update set token_enc = excluded.token_enc""".update.run.transact(
          xa
        )
        _ <- SecretJobs.run(xa, new sbirds.db.JobLock(xa, "test-node"), box)
        p <- row(plain)
        _ = assert(p._1.isEmpty && isV2(p._2), p)
        _ = assertEquals(p._2.flatMap(box.decrypt(_, ctx(plain))), Some("legacy-plain"))
        v <- row(v1)
        _ = assert(isV2(v._2), v)
        _ = assertEquals(v._2.flatMap(box.decrypt(_, ctx(v1))), Some("legacy-v1"))
        it <-
          sql"select token_enc from integration_token where user_id = ${l._2} and provider = 'skea'".query[String].unique
            .transact(xa)
        _ = assertEquals(
          (
            isV2(Some(it)),
            box.decrypt(it, sbirds.links.LinkClient.tokenContext(l._2, "skea"))
          ),
          (true, Some("old-token"))
        )
        // 別の行の暗号文は開けない
        _ = assertEquals(p._2.flatMap(box.decrypt(_, ctx(v1))), None)
      } yield ()
    }
  }

  test("メンションの候補: チャンネルのメンバーを、名前かメールアドレスの一部で絞れる（メールアドレスは返さない）") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      def ids(r: (Status, Json)) =
        r._2.asArray.toList.flatten.flatMap(_.hcursor.downField("user").get[UUID]("id").toOption)
      for {
        la <- e.login(s"作る人-$tag", admin = false)
        lb <- e.login(s"山田-$tag", admin = false)
        lc <- e.login(s"外の人-$tag", admin = false)
        (a, aId) = la
        (_, bId) = lb
        (_, cId) = lc
        _ <-
          sql"update app_user set email = ${s"taro.$tag@example.com"} where id = $bId".update.run.transact(xaFixture())
        _ <- sql"update app_user set email = ${s"hanako.$tag@example.com"} where id = $cId".update.run.transact(
          xaFixture()
        )
        ch <- channel(e, a, s"mention-$tag", "private")
        _ <- call(POST, s"/api/channels/$ch/members", Some(Json.obj("userIds" -> List(bId).asJson)), cookie = Some(a))
        all <- call(GET, s"/api/channels/$ch/members", cookie = Some(a))
        _ = assertEquals(ids(all).toSet, Set(aId, bId))
        byMail <- call(GET, s"/api/channels/$ch/members?q=TARO.$tag", cookie = Some(a))
        _ = assertEquals(ids(byMail), List(bId))
        _ = assert(!byMail._2.noSpaces.contains("example.com"), "メールアドレスは返さない")
        _ <- call(GET, s"/api/channels/$ch/members?q=hanako.$tag", cookie = Some(a)).map(r =>
          assertEquals(ids(r), Nil, "メンバーでない人は、メールアドレスが合っても出さない")
        )
        _ <- call(GET, s"/api/channels/$ch/members?q=%25", cookie = Some(a)).map(r => assertEquals(ids(r), Nil))
        _ <- call(GET, s"/api/users?q=hanako.$tag", cookie = Some(a)).map(r =>
          assertEquals(r._2.asArray.toList.flatten.flatMap(_.hcursor.get[UUID]("id").toOption), List(cId))
        )
      } yield ()
    }
  }
}
