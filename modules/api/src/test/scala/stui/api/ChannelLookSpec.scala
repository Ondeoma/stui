package stui.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import stui.shared.*

import java.util.UUID

/** 自分だけのチャンネルの表示名・カラーラベルと、投稿日時の形式. DB を使う. */
class ChannelLookSpec extends ApiDbSuite {

  private def env = new ApiTestEnv(xaFixture())

  test("表示名・色・アイコンは本人にだけ出て、元の名前は変わらない. 空で外れる. 正しくない値は断る") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = env
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      for {
        a <- e.login(s"見た目-$tag", admin = false).map(_._1)
        b <- e.login(s"ほか-$tag", admin = false).map(_._1)
        made <- call(
          POST,
          "/api/channels",
          Some(Json.obj("name" -> s"look-$tag".asJson, "kind" -> "public".asJson, "memberIds" -> Json.arr())),
          cookie = Some(a)
        )
        ch = made._2.as[ChannelDto].toOption.get.id
        _ <- call(POST, s"/api/channels/$ch/join", cookie = Some(b))
        prefs = (body: Json) => call(PATCH, s"/api/channels/$ch/prefs", Some(body), cookie = Some(a))
        look = (c: String) =>
          call(GET, s"/api/channels/$ch", cookie = Some(c)).map(_._2.as[ChannelDto].toOption.get)
            .map(x => (x.name, x.nickname, x.color, x.icon))
        set <- prefs(Json.obj("nickname" -> " 営業の部屋 ".asJson, "color" -> "red".asJson, "icon" -> "🍣".asJson))
        _ = assertEquals(set._1, Status.Ok, set._2.noSpaces)
        _ <- assertIO(look(a), (s"look-$tag", "営業の部屋", "red", "🍣"))
        _ <- assertIO(look(b), (s"look-$tag", "", "", ""))
        // 一覧にも出る. ほかの設定を変えても残る
        _ <- prefs(Json.obj("favorite" -> true.asJson))
        list <- call(GET, "/api/channels", cookie = Some(a))
        _ = assertEquals(
          list._2.as[List[ChannelDto]].toOption.get.find(_.id == ch).map(c => (c.nickname, c.color, c.favorite)),
          Some(("営業の部屋", "red", true))
        )
        _ <- assertIO(prefs(Json.obj("nickname" -> ("あ" * 81).asJson)).map(_._1), Status.BadRequest)
        _ <- assertIO(prefs(Json.obj("nickname" -> "a\nb".asJson)).map(_._1), Status.BadRequest)
        _ <- assertIO(prefs(Json.obj("color" -> "red;x".asJson)).map(_._1), Status.BadRequest)
        _ <- assertIO(look(a), (s"look-$tag", "営業の部屋", "red", "🍣"))
        // アイコンは絵文字 1 つか :名前: だけ
        _ <- List("abc", "🍣🍣", ":Bad Name:", "<b>").traverse_(x =>
          assertIO(prefs(Json.obj("icon" -> x.asJson)).map(_._1), Status.BadRequest)
        )
        _ <- assertIO(prefs(Json.obj("icon" -> ":my_logo:".asJson)).map(_._1), Status.Ok)
        _ <- assertIO(look(a).map(_._4), ":my_logo:")
        _ <- prefs(Json.obj("nickname" -> "".asJson, "color" -> "".asJson, "icon" -> "".asJson))
        _ <- assertIO(look(a), (s"look-$tag", "", "", ""))
      } yield ()
    }
  }

  test("投稿日時の形式と「3分前」の表示: 既定は時刻だけ・オン. 本人の分だけ変わり、知らない形式は断る") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = env
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      def get(c: String) = call(GET, "/api/me/ui-prefs", cookie = Some(c)).map(_._2.as[UiPrefsDto].toOption.get)
      def format(c: String) = get(c).map(_.timeFormat)
      def relative(c: String) = get(c).map(_.timeRelative)
      def put(c: String, f: String) =
        call(PUT, "/api/me/ui-prefs", Some(Json.obj("timeFormat" -> f.asJson)), cookie = Some(c)).map(_._1)
      for {
        a <- e.login(s"日時-$tag", admin = false).map(_._1)
        b <- e.login(s"日時2-$tag", admin = false).map(_._1)
        _ <- assertIO(format(a), TimeFormat.Default)
        _ <- assertIO(put(a, TimeFormat.DaySec), Status.Ok)
        _ <- assertIO(put(a, "x"), Status.BadRequest)
        _ <- assertIO(format(a), TimeFormat.DaySec)
        _ <- assertIO(format(b), TimeFormat.Default)
        _ <- assertIO(relative(a), Some(true))
        _ <- call(PUT, "/api/me/ui-prefs", Some(Json.obj("timeRelative" -> false.asJson)), cookie = Some(a))
        _ <- assertIO(relative(a), Some(false))
        _ <- assertIO(format(a), TimeFormat.DaySec)
        _ <- assertIO(relative(b), Some(true))
        // タブの最大数: 範囲の外は断る
        max =
          (n: Int) => call(PUT, "/api/me/ui-prefs", Some(Json.obj("tabMax" -> n.asJson)), cookie = Some(a)).map(_._1)
        _ <- assertIO(max(0), Status.BadRequest)
        _ <- assertIO(max(TabList.MaxMax + 1), Status.BadRequest)
        _ <- assertIO(max(TabList.MaxMax), Status.Ok)
        _ <- assertIO(get(a).map(_.tabMax), Some(TabList.MaxMax))
      } yield ()
    }
  }
}
