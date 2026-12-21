package stui.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*

import java.util.UUID

/** メンションの候補で上に出す人（スレッドで書いた人、チャンネルで最近書いた人）。DB を使う。 */
class MentionNearSpec extends ApiDbSuite {

  test("メンションの候補: スレッドで書いた人（新しい順）を先に、続けてチャンネルで最近書いた人（新しい順）。メンバー以外には返さない") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import Method.*
      for {
        la <- e.login(s"親-$tag", admin = false)
        lb <- e.login(s"返信-$tag", admin = false)
        lc <- e.login(s"前に-$tag", admin = false)
        ld <- e.login(s"後で-$tag", admin = false)
        lx <- e.login(s"よそ-$tag", admin = false)
        r <- e.call(
          POST,
          "/api/channels",
          Some(Json.obj(
            "name" -> s"near-$tag".asJson,
            "kind" -> "private".asJson,
            "memberIds" -> List(lb._2, lc._2, ld._2).asJson
          )),
          cookie = Some(la._1)
        )
        ch = r._2.hcursor.get[String]("id").toOption.get
        post = (who: String, body: Json) => e.call(POST, s"/api/channels/$ch/messages", Some(body), cookie = Some(who))
        root <- post(la._1, Json.obj("body" -> "相談です".asJson)).map(_._2.hcursor.get[String]("id").toOption.get)
        _ <- post(lc._1, Json.obj("body" -> "別の話".asJson))
        _ <- post(lb._1, Json.obj("body" -> "返します".asJson, "rootId" -> root.asJson))
        _ <- post(ld._1, Json.obj("body" -> "最後".asJson))
        near = (q: String, who: String) => e.call(GET, s"/api/channels/$ch/mention-near$q", cookie = Some(who))
        inThread <- near(s"?root=$root", la._1)
        inChannel <- near("", la._1)
        outsider <- near("", lx._1)
      } yield {
        assertEquals(inThread._2.as[List[UUID]].toOption.get, List(lb._2, la._2, ld._2, lc._2))
        assertEquals(inChannel._2.as[List[UUID]].toOption.get, List(ld._2, lb._2, lc._2, la._2))
        assert(outsider._1 != Status.Ok, outsider._1)
      }
    }
  }
}
