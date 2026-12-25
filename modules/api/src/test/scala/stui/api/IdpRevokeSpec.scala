package stui.api

import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.auth.Crypto
import sbirds.devidp.FakeIdp
import sbirds.http.UserEventRoutes
import stui.auth.ApiKeys

import java.util.UUID

/**
 * IdP（sruru）で使えなくなった人を止める（IdpUserEvents・/auth/user-events）.
 * DB を使う。TEST_DATABASE_URL がなければ飛ばす。
 */
class IdpRevokeSpec extends ApiDbSuite {

  private def skip = IO(assume(false, "TEST_DATABASE_URL が未設定"))

  private def mcp(e: ApiTestEnv, key: String): IO[Status] =
    e.call(
      Method.POST,
      "/mcp",
      Some(Json.obj("jsonrpc" -> "2.0".asJson, "id" -> 1.asJson, "method" -> "tools/list".asJson)),
      key = Some(key)
    ).map(_._1)

  /** 開発用のログインの人と、その人の APIキー・兄弟のサービスに出した連携のトークン. */
  private def person(e: ApiTestEnv, tag: String) =
    for {
      l <- e.login(s"IdP-$tag", admin = false)
      (cookie, uid) = l
      (key, prefix) = ApiKeys.generate()
      _ <- e.users.createKey(uid, "鍵", prefix, Crypto.sha256(key), List("read", "write"), None)
      (oauth, oprefix) = ApiKeys.generate()
      _ <- new sbirds.oauth.OAuthKeyStore(xaFixture())
        .replaceKey(uid, "skea", "skea 連携", oprefix, Crypto.sha256(oauth), List("read", "write"))
    } yield (cookie, uid, key, oauth, s"dev:IdP-$tag")

  test("revoked でセッションが消え、APIキー・連携のトークン・MCP も断る. restored で戻り、ログインでも戻る") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val h = new IdpUserEvents(e.users)
      import e.call
      import Method.*
      for {
        p <- person(e, UUID.randomUUID().toString.take(8))
        (cookie, uid, key, oauth, sub) = p
        r <- call(GET, "/api/me", key = Some(oauth))
        _ = assertEquals(r._1, Status.Ok)
        c <- call(
          POST,
          "/api/channels",
          Some(Json.obj(
            "name" -> s"idp-${uid.toString.take(8)}".asJson,
            "kind" -> "private".asJson,
            "memberIds" -> Json.arr()
          )),
          cookie = Some(cookie)
        )
        ch = UUID.fromString(c._2.hcursor.get[String]("id").toOption.get)
        _ <- h.revoked(sub, "access_removed")
        _ <- h.revoked(sub, "disabled") // 何度呼ばれても同じ（最初の時刻を残し、理由は新しいもの）
        row <- sql"select idp_revoked_at is not null, idp_revoked_reason from app_user where id = $uid"
          .query[(Boolean, Option[String])].unique.transact(xaFixture())
        _ = assertEquals(row, (true, Some("disabled")))
        n <- sql"select count(*) from session where user_id = $uid".query[Long].unique.transact(xaFixture())
        _ = assertEquals(n, 0L)
        r <- call(GET, "/api/me", cookie = Some(cookie))
        _ = assertEquals(r._1, Status.Unauthorized)
        r <- call(GET, "/api/me", key = Some(key))
        _ = assertEquals(r._1, Status.Unauthorized)
        r <- call(GET, "/api/me", key = Some(oauth))
        _ = assertEquals(r._1, Status.Unauthorized)
        s <- mcp(e, key)
        _ = assertEquals(s, Status.Unauthorized)
        // 通知の宛先・予約投稿の実行ユーザーとしても使わない
        f <- e.sess.sessionFor(uid)
        _ = assertEquals(f, None)
        rs <- e.channels.recipientsIO(ch)
        _ = assert(!rs.exists(_.userId == uid))
        // 管理画面の一覧で分かる
        // 試験の DB に利用者がたまると先頭 500 人に入らないので、名前（IdP-<tag>）で絞る
        l <- e.users.list(Some(sub.stripPrefix("dev:")), includeDisabled = true)
        _ = assertEquals(l.find(_.id == uid).map(_.idpRevoked), Some(true))
        // 戻す: トークンは消していないので、そのまま使える
        _ <- h.restored(sub)
        r <- call(GET, "/api/me", key = Some(key))
        _ = assertEquals(r._1, Status.Ok)
        r <- call(GET, "/api/me", key = Some(oauth))
        _ = assertEquals(r._1, Status.Ok)
        // ログインできたら戻る
        _ <- h.revoked(sub, "disabled")
        l2 <- e.login(sub.stripPrefix("dev:"), admin = false)
        r <- call(GET, "/api/me", cookie = Some(l2._1))
        _ = assertEquals(r._1, Status.Ok)
        // 知らない sub は何もしない
        _ <- h.revoked(s"nobody-${UUID.randomUUID()}", "deleted")
        _ <- h.restored(s"nobody-${UUID.randomUUID()}")
      } yield ()
    }
  }

  test("IdP で止めた人は、ユーザー・参加させる人・メンションの候補に出ない（戻すと出る. メンバーの一覧には残る）") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val h = new IdpUserEvents(e.users)
      val tag = UUID.randomUUID().toString.take(8)
      for {
        p <- person(e, tag)
        (cookie, uid, _, _, sub) = p
        c <- e.call(
          Method.POST,
          "/api/channels",
          Some(Json.obj("name" -> s"cand-$tag".asJson, "kind" -> "private".asJson, "memberIds" -> Json.arr())),
          cookie = Some(cookie)
        )
        ch = UUID.fromString(c._2.hcursor.get[String]("id").toOption.get)
        shown = (in: Boolean) =>
          for {
            found <- e.users.list(Some(s"IdP-$tag"), includeDisabled = false)
            active <- e.channels.activeUsers(List(uid))
            ms <- e.channels.members(ch)
          } yield {
            assertEquals(found.exists(_.id == uid), in, "ユーザーの候補")
            assertEquals(active, if in then List(uid) else Nil, "参加させる人・DM の相手")
            assertEquals(ms.find(_.user.id == uid).map(_.idpRevoked), Some(!in), "メンバーの一覧には残し、候補からだけ外す")
          }
        _ <- shown(true)
        _ <- h.revoked(sub, "disabled")
        _ <- shown(false)
        _ <- h.restored(sub)
        _ <- shown(true)
      } yield ()
    }
  }

  test("restored は管理者が付けた disabled を外さない") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val h = new IdpUserEvents(e.users)
      for {
        p <- person(e, UUID.randomUUID().toString.take(8))
        (_, uid, key, _, sub) = p
        _ <- e.users.update(uid, None, Some(true))
        _ <- h.revoked(sub, "disabled")
        _ <- h.restored(sub)
        u <- e.users.find(uid)
        _ = assertEquals(u.map(_.disabled), Some(true))
        r <- e.call(Method.GET, "/api/me", key = Some(key))
        _ = assertEquals(r._1, Status.Unauthorized)
        subs <- e.users.oidcSubs
        _ = assert(!subs.contains(sub), "開発用のログインの人は照らし合わせない")
      } yield ()
    }
  }

  test("/auth/user-events: 署名の合う知らせで止め・戻す. 偽の JWT は 401") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val h = new IdpUserEvents(e.users)
      for {
        oidc <- FakeIdp.oidc
        app = UserEventRoutes(oidc, h).orNotFound
        p <- person(e, UUID.randomUUID().toString.take(8))
        (_, uid, key, _, sub) = p
        fake <- app.run(FakeIdp.post(FakeIdp.revoked(sub, forged = true)))
        _ = assertEquals(fake.status, Status.Unauthorized)
        r <- e.call(Method.GET, "/api/me", key = Some(key))
        _ = assertEquals(r._1, Status.Ok)
        ok <- app.run(FakeIdp.post(FakeIdp.revoked(sub, "consent_revoked")))
        _ = assertEquals(ok.status, Status.NoContent)
        r <- e.call(Method.GET, "/api/me", key = Some(key))
        _ = assertEquals(r._1, Status.Unauthorized)
        back <- app.run(FakeIdp.post(FakeIdp.updated(sub)))
        _ = assertEquals(back.status, Status.NoContent)
        r <- e.call(Method.GET, "/api/me", key = Some(key))
        _ = assertEquals(r._1, Status.Ok)
      } yield ()
    }
  }

  test("/auth/user-events: 名前・メールアドレス・画像の変更を、ログインを待たずに合わせる. 無い値は今のまま") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      for {
        oidc <- FakeIdp.oidc
        app = UserEventRoutes(oidc, new IdpUserEvents(e.users)).orNotFound
        p <- person(e, tag)
        (_, uid, _, _, sub) = p
        send = (sub: String, claims: Json) =>
          app.run(FakeIdp.post(FakeIdp.updated(sub, claims))).map(r => assertEquals(r.status, Status.NoContent))
        now = e.users.find(uid).map(_.map(u => (u.name, u.email, u.avatarUrl)))
        verified = sql"select email_verified from app_user where id = $uid".query[Boolean].unique.transact(xaFixture())
        _ <- send(
          sub,
          Json.obj(
            "name" -> s"改名-$tag".asJson,
            "email" -> s"$tag@example.com".asJson,
            "email_verified" -> true.asJson,
            "picture" -> "https://idp.example.com/avatars/1".asJson,
            "updated_at" -> 1700000000L.asJson
          )
        )
        // 画像の URL は変わらないので、変わった時刻を版に付ける
        want = Some((s"改名-$tag", Some(s"$tag@example.com"), Some("https://idp.example.com/avatars/1?v=1700000000")))
        _ <- now.map(assertEquals(_, want))
        _ <- verified.map(assertEquals(_, true))
        _ <- send(sub, Json.obj())
        _ <- now.map(assertEquals(_, want))
        // 知らない人は作らない
        ghost = s"nobody-$tag"
        _ <- send(ghost, Json.obj("name" -> "だれか".asJson))
        n <- sql"select count(*) from app_user where sub = $ghost".query[Long].unique.transact(xaFixture())
      } yield assertEquals(n, 0L)
    }
  }
}
