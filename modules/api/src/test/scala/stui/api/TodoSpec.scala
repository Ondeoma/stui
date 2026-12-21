package stui.api

import sbirds.links.{GoogleConfig, GoogleLink, IntegrationTokenStore, LinkClient, LinkConfig}
import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import stui.core.*
import stui.db.*
import stui.shared.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/** Todo（チャンネルの Todo・個人の Todo・期日の通知・カレンダー・skea での起票）. DB を使う. */
class TodoSpec extends ApiDbSuite {

  private def skip = IO(assume(false, "TEST_DATABASE_URL が未設定"))

  test("TodoTime: 期日の n 日前の時刻・日時の指定・決まらないもの") {
    val tokyo = Op.zone("Asia/Tokyo")
    val due = Some(LocalDate.parse("2026-12-24"))
    assertEquals(TodoTime.remindAt("d0@09:00", due, tokyo), Some(Instant.parse("2026-12-24T00:00:00Z")))
    assertEquals(TodoTime.remindAt("d1@18:30", due, tokyo), Some(Instant.parse("2026-12-23T09:30:00Z")))
    assertEquals(TodoTime.remindAt("d0@09:00", None, tokyo), None)
    assertEquals(TodoTime.remindAt("at:2026-12-20T01:00:00Z", None, tokyo), Some(Instant.parse("2026-12-20T01:00:00Z")))
    assert(TodoTime.validNotice("d30@23:59"))
    assert(!TodoTime.validNotice("d31@09:00"))
    assert(!TodoTime.validNotice("d0@9:00"))
    assert(!TodoTime.validNotice("at:あした"))
    assertEquals(TodoNotice.label("d1@09:00"), "前日 09:00")
  }

  /** 偽の skuaka・skea・Google. 受けた要求（メソッド パス 本文）を覚える. skea の起票は writeOk のときだけ通す. */
  private def fake(seen: Ref[IO, List[String]], writeOk: Ref[IO, Boolean], gtasks: Ref[IO, Json]) =
    Client.fromHttpApp(HttpRoutes.of[IO] {
      case r @ GET -> Root / "skuaka" / "api" / "calendars" if bearer(r, "sk") =>
        Ok(Json.arr(
          Json.obj("id" -> UUID.randomUUID().asJson, "role" -> "view".asJson, "primary" -> true.asJson),
          Json.obj(
            "id" -> UUID.fromString("00000000-0000-0000-0000-0000000000c1").asJson,
            "role" -> "owner".asJson,
            "primary" -> true.asJson
          )
        ))
      case r @ POST -> Root / "skuaka" / "api" / "events" if bearer(r, "sk") =>
        r.as[Json].flatMap(j =>
          seen.update(_ :+ s"skuaka POST ${j.noSpaces}") *> Created(Json.obj("id" -> UUID.randomUUID().asJson))
        )
      case r @ DELETE -> Root / "skuaka" / "api" / "events" / _ if bearer(r, "sk") =>
        seen.update(_ :+ "skuaka DELETE") *> NoContent()
      case r @ GET -> Root / "skuaka" / "api" / "events" / _ if bearer(r, "sk") =>
        Ok(Json.obj(
          "calendarId" -> UUID.fromString("00000000-0000-0000-0000-0000000000c1").asJson,
          "version" -> 3.asJson
        ))
      case r @ PUT -> Root / "skuaka" / "api" / "events" / _ if bearer(r, "sk") =>
        r.as[Json].flatMap(j => seen.update(_ :+ s"skuaka PUT ${j.noSpaces}") *> Ok(Json.obj()))
      case r @ POST -> Root / "google" / "lists" / "@default" / "tasks" if bearer(r, "g-acc") =>
        r.as[Json].flatMap(j =>
          seen.update(_ :+ s"google POST ${j.noSpaces}") *>
            Ok(Json.obj("id" -> "gev1".asJson, "webViewLink" -> "https://tasks.google.com/task/gev1".asJson))
        )
      case r @ PATCH -> Root / "google" / "lists" / "@default" / "tasks" / "gev1" if bearer(r, "g-acc") =>
        r.as[Json].flatMap(j => seen.update(_ :+ s"google PATCH ${j.noSpaces}") *> Ok(Json.obj("id" -> "gev1".asJson)))
      case r @ GET -> Root / "google" / "lists" / "@default" / "tasks" if bearer(r, "g-acc") =>
        seen.update(_ :+ s"google GET ${r.uri.query.renderString}") *> gtasks.get.flatMap(Ok(_))
      case r @ POST -> Root / "google" / "token" =>
        Ok(Json.obj("access_token" -> "g-acc".asJson, "expires_in" -> 3600.asJson))
      case r @ GET -> Root / "skea" / "api" / "projects" if bearer(r, "se") =>
        Ok(Json.arr(
          Json.obj(
            "id" -> UUID.fromString("00000000-0000-0000-0000-0000000000a1").asJson,
            "key" -> "OPS".asJson,
            "name" -> "運用".asJson,
            "archived" -> false.asJson
          ),
          Json.obj(
            "id" -> UUID.randomUUID().asJson,
            "key" -> "OLD".asJson,
            "name" -> "昔".asJson,
            "archived" -> true.asJson
          )
        ))
      case r @ POST -> Root / "skea" / "api" / "projects" / _ / "tasks" if bearer(r, "se") =>
        writeOk.get.flatMap(ok =>
          if ok then
            r.as[Json].flatMap(j =>
              seen.update(_ :+ s"skea POST ${j.noSpaces}") *> Created(Json.obj("key" -> "OPS-12".asJson))
            )
          else Forbidden()
        )
      case _ => Unauthorized(org.http4s.headers.`WWW-Authenticate`(Challenge("Bearer", "x")))
    }.orNotFound)

  private def bearer(r: Request[IO], t: String) =
    r.headers.get[Authorization].exists(_.credentials.renderString == s"Bearer $t")

  test("チャンネルの Todo: メッセージから作り、メンバーで共有する. 担当者はメンバーだけ. 個人の Todo は本人だけ") {
    if dbCfg.isEmpty then skip
    else {
      val xa = xaFixture()
      val e = new ApiTestEnv(xa)
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      for {
        seen <- Ref.of[IO, List[String]](Nil)
        writeOk <- Ref.of[IO, Boolean](true)
        gtasks <- Ref.of[IO, Json](Json.obj())
        http = fake(seen, writeOk, gtasks)
        tokens = new IntegrationTokenStore(xa)
        links = Map(
          "skuaka" -> new LinkClient(
            LinkConfig("skuaka", "https://cal.test", "http://x/skuaka", "c", "s", "read write"),
            http,
            tokens,
            TestBox.box
          ),
          "skea" -> new LinkClient(
            LinkConfig("skea", "https://tasks.test", "http://x/skea", "c", "s", "read write"),
            http,
            tokens,
            TestBox.box
          )
        )
        g <- GoogleLink.create(
          GoogleConfig(
            "gc",
            "gs",
            GoogleLink.TasksScope,
            "https://g.test/auth",
            "http://x/google/token",
            "http://x/google/revoke"
          ),
          http,
          tokens,
          TestBox.box
        )
        svc = new TodoService(
          new TodoStore(xa, e.messages),
          e.channels,
          e.access,
          new TodoLinks(links, Some(g), "https://chat.test", "http://x/google"),
          e.chat,
          new NotifyService(e.activity, e.api, 60),
          e.users.bot("bot:stui", "stui リマインダー")
        )
        routes = new TodoRoutes(svc, e.sess, e.access).routes
        todo = (m: Method, path: String, body: Option[Json], cookie: String) =>
          routes.orNotFound.run {
            val r = Request[IO](m, Uri.unsafeFromString(path)).addCookie(e.api.cookieName, cookie)
            body.fold(r)(r.withEntity(_))
          }.flatMap(r => r.as[Json].handleError(_ => Json.Null).map(r.status -> _))
        la <- e.login(s"作る人-$tag", admin = false)
        lb <- e.login(s"担当-$tag", admin = false)
        lc <- e.login(s"外の人-$tag", admin = false)
        (a, aId) = la
        (b, bId) = lb
        (c, cId) = lc
        ch <- call(
          POST,
          "/api/channels",
          Some(Json.obj("name" -> s"todo-$tag".asJson, "kind" -> "private".asJson, "memberIds" -> List(bId).asJson)),
          cookie = Some(a)
        )
          .map(_._2.hcursor.get[UUID]("id").toOption.get)
        msg <- call(POST, s"/api/channels/$ch/messages", Some(Json.obj("body" -> "見積もりを出す".asJson)), cookie = Some(a))
          .map(_._2.hcursor.get[UUID]("id").toOption.get)
        // 担当者がメンバーでなければ断る
        bad <- todo(
          POST,
          "/api/todos",
          Some(TodoReq(Some(ch), "見積もり", None, Some(msg), Some(cId), None, None, None).asJson),
          a
        )
        _ = assertEquals(bad._2.hcursor.get[String]("code").toOption, Some("STUI-4204"))
        made <- todo(
          POST,
          "/api/todos",
          Some(TodoReq(
            Some(ch),
            " 見積もりを  出す ",
            Some("A社"),
            Some(msg),
            Some(bId),
            Some("2099-12-24"),
            None,
            None
          ).asJson),
          a
        )
        _ = assertEquals(made._1, Status.Created)
        t = made._2.as[TodoDto].toOption.get
        _ = assertEquals(t.title, "見積もりを 出す")
        _ = assertEquals(t.assignee.map(_.id), Some(bId))
        _ = assertEquals(t.message.map(_.id), Some(msg))
        _ = assertEquals(t.notices, List(TodoNotice.Default)) // 期日があれば当日の朝
        // メンバーは見られる. 外の人には無いものとして 404
        list <- todo(GET, s"/api/todos?channel=$ch", None, b)
        _ = assertEquals(list._2.as[List[TodoDto]].toOption.get.map(_.id), List(t.id))
        out <- todo(GET, s"/api/todos/${t.id}", None, c)
        _ = assertEquals(out._1, Status.NotFound)
        outList <- todo(GET, s"/api/todos?channel=$ch", None, c)
        _ = assertEquals(outList._1, Status.NotFound)
        // 担当の人の「自分の Todo」に出る
        mineB <- todo(GET, "/api/todos", None, b)
        _ = assert(mineB._2.as[List[TodoDto]].toOption.get.exists(_.id == t.id))
        // 個人の Todo は本人だけ
        own <- todo(POST, "/api/todos", Some(TodoReq(None, "自分の用事", None, None, Some(bId), None, None, None).asJson), a)
        o = own._2.as[TodoDto].toOption.get
        _ = assertEquals(o.assignee, None) // 個人の Todo に担当者は付けない
        _ = assertEquals(o.notices, Nil) // 期日が無ければ通知も無い
        hidden <- todo(GET, s"/api/todos/${o.id}", None, b)
        _ = assertEquals(hidden._1, Status.NotFound)
        hiddenPatch <- todo(PATCH, s"/api/todos/${o.id}", Some(TodoPatch(done = Some(true)).asJson), b)
        _ = assertEquals(hiddenPatch._1, Status.NotFound)
        // 期日と通知を変える. 完了にすると一覧から外れる
        p1 <- todo(
          PATCH,
          s"/api/todos/${t.id}",
          Some(TodoPatch(dueTime = Some("14:00"), notices = Some(List("d1@09:00", "d0@09:00"))).asJson),
          b
        )
        _ = assertEquals(
          p1._2.as[TodoDto].toOption.map(x => (x.dueTime, x.notices.toSet)),
          Some((Some("14:00"), Set("d1@09:00", "d0@09:00")))
        )
        badN <- todo(PATCH, s"/api/todos/${t.id}", Some(TodoPatch(notices = Some(List("d0@9時"))).asJson), b)
        _ = assertEquals(badN._1, Status.BadRequest)
        done <- todo(PATCH, s"/api/todos/${t.id}", Some(TodoPatch(done = Some(true)).asJson), b)
        _ = assert(done._2.as[TodoDto].toOption.get.done)
        undone <- todo(GET, s"/api/todos?channel=$ch", None, a)
        _ = assertEquals(undone._2.as[List[TodoDto]].toOption.get, Nil)
        withDone <- todo(GET, s"/api/todos?channel=$ch&done=true", None, a)
        _ = assertEquals(withDone._2.as[List[TodoDto]].toOption.get.map(_.id), List(t.id))
        _ <- todo(PATCH, s"/api/todos/${t.id}", Some(TodoPatch(done = Some(false)).asJson), b)
        // カレンダー: 連携していなければ 409. 連携すれば自分のメインのカレンダーに終日の予定を作る
        nc <- todo(POST, s"/api/todos/${o.id}/calendar/skuaka", None, a)
        _ = assertEquals(nc._1, Status.BadRequest) // 個人の Todo に期日が無い
        notLinked <- todo(POST, s"/api/todos/${t.id}/calendar/skuaka", None, a)
        _ = assertEquals(notLinked._2.hcursor.get[String]("code").toOption, Some("STUI-4207"))
        _ <- tokens.saveToken(aId, "skuaka", TestBox.box.encrypt("sk", LinkClient.tokenContext(aId, "skuaka")))
        _ <- tokens.saveToken(aId, "google", TestBox.box.encrypt("g-ref", LinkClient.tokenContext(aId, "google")))
        _ <- tokens.saveToken(aId, "skea", TestBox.box.encrypt("se", LinkClient.tokenContext(aId, "skea")))
        sk <- todo(POST, s"/api/todos/${t.id}/calendar/skuaka", None, a)
        _ = assertEquals(sk._2.as[TodoDto].toOption.get.events.map(_.provider), List("skuaka"))
        gg <- todo(POST, s"/api/todos/${t.id}/calendar/google", None, a)
        _ = assertEquals(
          gg._2.as[TodoDto].toOption.get.events,
          List(
            TodoEventDto("google", Some("https://tasks.google.com/task/gev1")),
            TodoEventDto("skuaka", Some("https://cal.test"))
          )
        )
        // 予定は入れた人だけに出る
        bView <- todo(GET, s"/api/todos/${t.id}", None, b)
        _ = assertEquals(bView._2.as[TodoDto].toOption.get.events, Nil)
        s1 <- seen.get
        _ = assert(s1.exists(x =>
          x.startsWith("skuaka POST") && x.contains("\"calendarId\":\"00000000-0000-0000-0000-0000000000c1\"") &&
            x.contains("\"allDay\":false")
        ))
        // Google ToDo リストのタスクは期日の日付だけ. 時刻はメモに書く
        _ = assert(
          s1.exists(x =>
            x.startsWith("google POST") && x.contains("\"due\":\"2099-12-24T00:00:00.000Z\"") &&
              x.contains("期日の時刻: 14:00") && x.contains("\"status\":\"needsAction\"")
          ),
          s1.toString
        )
        // 題名を変えると Google のタスクも直す（待たないので少し待つ）
        _ <- todo(PATCH, s"/api/todos/${t.id}", Some(TodoPatch(title = Some("見積もりを送る")).asJson), a)
        _ <- IO.sleep(scala.concurrent.duration.DurationInt(300).millis)
        s2 <- seen.get
        _ = assert(s2.exists(x => x.startsWith("google PATCH") && x.contains("見積もりを送る")), s2.toString)
        _ = assert(
          s2.exists(x => x.startsWith("skuaka PUT") && x.contains("見積もりを送る") && x.contains("\"version\":3")),
          s2.toString
        )
        // 完了にすると Google のタスクも完了にする
        _ <- todo(PATCH, s"/api/todos/${t.id}", Some(TodoPatch(done = Some(true)).asJson), a)
        _ <- IO.sleep(scala.concurrent.duration.DurationInt(300).millis)
        s3 <- seen.get
        _ = assert(s3.exists(x => x.startsWith("google PATCH") && x.contains("\"status\":\"completed\"")), s3.toString)
        _ <- todo(PATCH, s"/api/todos/${t.id}", Some(TodoPatch(done = Some(false)).asJson), a)
        // Google ToDo リストで完了にしたことを取り込む. 戻したことも取り込む. stui で後から変えたものは写さない
        task = (status: String, at: Instant, deleted: Boolean) =>
          gtasks.set(Json.obj("items" -> Json.arr(Json.obj(
            "id" -> "gev1".asJson,
            "status" -> status.asJson,
            "deleted" -> deleted.asJson,
            "updated" -> at.toString.asJson
          ))))
        isDone = () => todo(GET, s"/api/todos/${t.id}", None, a).map(_._2.as[TodoDto].toOption.get.done)
        _ <- IO.sleep(scala.concurrent.duration.DurationInt(20).millis)
        _ <- task("completed", Instant.now(), false)
        _ <- svc.syncGoogle
        d1 <- isDone()
        _ = assert(d1)
        _ <- task("needsAction", Instant.now().minusSeconds(3600), false) // stui で完了にした後の古い状態
        _ <- svc.syncGoogle
        d2 <- isDone()
        _ = assert(d2)
        _ <- IO.sleep(scala.concurrent.duration.DurationInt(20).millis)
        _ <- task("needsAction", Instant.now(), false)
        _ <- svc.syncGoogle
        d3 <- isDone()
        _ = assert(!d3)
        sg <- seen.get
        _ = assert(sg.exists(x => x.startsWith("google GET") && x.contains("updatedMin=")), sg.toString)
        // Google で消したタスクは、覚えだけ消す（Todo は残す）
        _ <- task("needsAction", Instant.now(), true)
        _ <- svc.syncGoogle
        afterDel <- todo(GET, s"/api/todos/${t.id}", None, a)
        _ = assertEquals(afterDel._2.as[TodoDto].toOption.get.events.map(_.provider), List("skuaka"))
        // skea: アーカイブしたプロジェクトは出さない. 書き込みの許可が無ければ 403 の文言. 起票は 1 回だけ
        ps <- todo(GET, "/api/todos/skea/projects", None, a)
        _ = assertEquals(ps._2.as[List[SkeaProjectDto]].toOption.get.map(_.key), List("OPS"))
        _ <- writeOk.set(false)
        ng <- todo(POST, s"/api/todos/${t.id}/skea", Some(Json.obj("projectId" -> UUID.randomUUID().asJson)), a)
        _ = assertEquals(ng._2.hcursor.get[String]("code").toOption, Some("STUI-4209"))
        _ <- writeOk.set(true)
        filed <- todo(POST, s"/api/todos/${t.id}/skea", Some(Json.obj("projectId" -> UUID.randomUUID().asJson)), a)
        _ = assertEquals(filed._2.as[TodoDto].toOption.get.skeaKey, Some("OPS-12"))
        again <- todo(POST, s"/api/todos/${t.id}/skea", Some(Json.obj("projectId" -> UUID.randomUUID().asJson)), a)
        _ = assertEquals(again._1, Status.Conflict)
        s3 <- seen.get
        _ = assert(
          s3.exists(x =>
            x.startsWith("skea POST") && x.contains(s"https://chat.test/m/$msg") && x.contains("2099-12-24")
          ),
          s3.toString
        )
        // 消すと予定も消す
        del <- todo(DELETE, s"/api/todos/${t.id}", None, b)
        _ = assertEquals(del._1, Status.NoContent)
        s4 <- seen.get
        _ = assert(s4.contains("skuaka DELETE"))
      } yield ()
    }
  }

  test("期日の通知: 時刻になったら担当者に DM で知らせる. 完了したもの・過ぎていたものは送らない") {
    if dbCfg.isEmpty then skip
    else {
      val xa = xaFixture()
      val e = new ApiTestEnv(xa)
      val tag = UUID.randomUUID().toString.take(8)
      val store = new TodoStore(xa, e.messages)
      val svc = new TodoService(
        store,
        e.channels,
        e.access,
        new TodoLinks(Map.empty, None, "https://chat.test"),
        e.chat,
        new NotifyService(e.activity, e.api, 60),
        e.users.bot("bot:stui", "stui リマインダー")
      )
      for {
        la <- e.login(s"通知-$tag", admin = false)
        (a, aId) = la
        s <- e.sess.sessionFor(aId).map(_.get)
        past = Instant.now().minusSeconds(3600).toString
        // 作ったときに過ぎていた通知は送ったことにする
        t1 <- svc.create(
          s,
          TodoReq(None, s"昨日の用事-$tag", None, None, None, None, None, Some(List(s"at:$past")))
        ).map(_.toOption.get)
        t2 <- svc.create(
          s,
          TodoReq(None, s"今日の用事-$tag", None, None, None, Some(LocalDate.now().plusDays(1).toString), None, None)
        ).map(_.toOption.get)
        t3 <- svc.create(
          s,
          TodoReq(None, s"済んだ用事-$tag", None, None, None, Some(LocalDate.now().plusDays(1).toString), None, None)
        ).map(_.toOption.get)
        _ <- svc.update(s, t3.id, TodoPatch(done = Some(true)))
        // 時刻になったことにする
        _ <-
          sql"update todo_notice set remind_at = now() - interval '1 minute' where todo_id in (${t2.id}, ${t3.id})".update.run.transact(
            xa
          )
        _ <- svc.fireDue
        _ <- svc.fireDue
        dm <- sql"""select m.body_text from message m join channel c on c.id = m.channel_id
                    join channel_member cm on cm.channel_id = c.id and cm.user_id = $aId
                    where c.kind = 'dm' and m.body_text like ${s"%用事-$tag%"}""".query[String].to[List].transact(xa)
      } yield {
        assertEquals(dm.size, 1, dm.toString)
        assert(dm.head.contains(s"今日の用事-$tag"))
        assert(dm.head.contains("Todo の期日"))
        assert(t1.notices.nonEmpty)
      }
    }
  }

  test("期日をカレンダーに自動で入れる: 担当の連携しているカレンダーに入れ、担当が替わったら・期日を外したら消す. 個人設定で切れる") {
    if dbCfg.isEmpty then skip
    else {
      val xa = xaFixture()
      val e = new ApiTestEnv(xa)
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      val prefs = new WorkHoursStore(xa)
      for {
        seen <- Ref.of[IO, List[String]](Nil)
        writeOk <- Ref.of[IO, Boolean](true)
        gtasks <- Ref.of[IO, Json](Json.obj())
        http = fake(seen, writeOk, gtasks)
        tokens = new IntegrationTokenStore(xa)
        links = Map(
          "skuaka" -> new LinkClient(
            LinkConfig("skuaka", "https://cal.test", "http://x/skuaka", "c", "s", "read write"),
            http,
            tokens,
            TestBox.box
          )
        )
        g <- GoogleLink.create(
          GoogleConfig(
            "gc",
            "gs",
            GoogleLink.TasksScope,
            "https://g.test/auth",
            "http://x/google/token",
            "http://x/google/revoke"
          ),
          http,
          tokens,
          TestBox.box
        )
        store = new TodoStore(xa, e.messages)
        svc = new TodoService(
          store,
          e.channels,
          e.access,
          new TodoLinks(links, Some(g), "https://chat.test", "http://x/google"),
          e.chat,
          new NotifyService(e.activity, e.api, 60),
          e.users.bot("bot:stui", "stui リマインダー")
        )
        la <- e.login(s"自動-$tag", admin = false)
        lb <- e.login(s"担当-$tag", admin = false)
        (a, aId) = la
        (_, bId) = lb
        sa <- e.sess.sessionFor(aId).map(_.get)
        // a は skuaka と Google、b は skuaka だけ連携している
        _ <- tokens.saveToken(aId, "skuaka", TestBox.box.encrypt("sk", LinkClient.tokenContext(aId, "skuaka")))
        _ <- tokens.saveToken(aId, "google", TestBox.box.encrypt("g-ref", LinkClient.tokenContext(aId, "google")))
        _ <- tokens.saveToken(bId, "skuaka", TestBox.box.encrypt("sk", LinkClient.tokenContext(bId, "skuaka")))
        // 期日のある自分の Todo は、作ったときに両方に入る. 期日が無ければ入れない
        t1 <- svc.create(
          sa,
          TodoReq(None, s"自分-$tag", None, None, None, Some("2099-01-10"), None, None)
        ).map(_.toOption.get)
        _ = assertEquals(t1.events.map(_.provider), List("google", "skuaka"))
        t0 <- svc.create(sa, TodoReq(None, s"期日なし-$tag", None, None, None, None, None, None)).map(_.toOption.get)
        _ = assertEquals(t0.events, Nil)
        // 後から期日を入れたら入る
        t0b <- svc.update(sa, t0.id, TodoPatch(dueDate = Some("2099-01-11"))).map(_.toOption.get)
        _ = assertEquals(t0b.events.map(_.provider), List("google", "skuaka"))
        // 期日を外したら予定も消す
        t0c <- svc.update(sa, t0.id, TodoPatch(dueDate = Some(""))).map(_.toOption.get)
        _ = assertEquals(t0c.events, Nil)
        _ <- assertIO(store.events(t0.id), Nil)
        // チャンネルの Todo: 担当の a のカレンダーに入れ、b に替えたら a からは消して b に入れる
        ch <- call(
          POST,
          "/api/channels",
          Some(Json.obj("name" -> s"auto-$tag".asJson, "kind" -> "private".asJson, "memberIds" -> List(bId).asJson)),
          cookie = Some(a)
        )
          .map(_._2.hcursor.get[UUID]("id").toOption.get)
        t2 <- svc.create(
          sa,
          TodoReq(Some(ch), s"担当-$tag", None, None, Some(aId), Some("2099-01-12"), None, None)
        ).map(_.toOption.get)
        _ = assertEquals(t2.events.map(_.provider), List("google", "skuaka"))
        _ <- seen.set(Nil)
        _ <- svc.update(sa, t2.id, TodoPatch(assigneeId = Some(bId.toString)))
        evs <- store.events(t2.id)
        _ = assertEquals(evs.map(x => (x.userId, x.provider)), List((bId, "skuaka")))
        s1 <- seen.get
        _ = assert(s1.contains("skuaka DELETE"), s1.toString)
        // 個人設定で切ったら入れない
        _ <- prefs.setUiPrefs(aId, UiPrefsReq(todoCalendar = Some(false)))
        _ <- assertIO(prefs.uiPrefs(aId).map(_.todoCalendar), false)
        t3 <- svc.create(
          sa,
          TodoReq(None, s"切った-$tag", None, None, None, Some("2099-01-13"), None, None)
        ).map(_.toOption.get)
        _ = assertEquals(t3.events, Nil)
      } yield ()
    }
  }
}
