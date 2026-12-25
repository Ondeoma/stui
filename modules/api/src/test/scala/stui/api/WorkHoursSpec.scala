package stui.api

import sbirds.push.{PushService, PushStore, Subscription, WebPush}
import cats.effect.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import stui.core.*
import stui.db.*
import stui.shared.*

import java.time.Instant
import java.util.{Base64, UUID}
import scala.concurrent.duration.*

/**
 * 営業時間: 営業時間外のプッシュ通知は溜め、営業時間に入ったら送る（既読の分は送らない. 同じ印はまとめる）.
 * DB を使う. TEST_DATABASE_URL がなければ飛ばす.
 */
class WorkHoursSpec extends ApiDbSuite {

  private def push(at: Instant, tag: Option[String], title: String = "t") =
    DeferredPush(UUID.randomUUID(), None, title, "本文", "/c/x", tag, at)

  test("WorkHours.validate: 曜日・時刻の確かめと並べ替え") {
    val ok =
      WorkHours.validate(WorkHoursDto(true, List(WorkDayDto(3, "10:00", "24:00"), WorkDayDto(1, " 09:00", "18:00"))))
    assertEquals(ok.map(_.days.map(_.day)), Right(List(1, 3)))
    assertEquals(ok.map(_.days.head.start), Right("09:00"))
    assert(WorkHours.validate(WorkHoursDto(true, List(WorkDayDto(8, "09:00", "18:00")))).isLeft)
    assert(WorkHours.validate(WorkHoursDto(
      true,
      List(WorkDayDto(1, "09:00", "18:00"), WorkDayDto(1, "19:00", "20:00"))
    )).isLeft)
    assert(WorkHours.validate(WorkHoursDto(true, List(WorkDayDto(1, "18:00", "09:00")))).isLeft)
    assert(WorkHours.validate(WorkHoursDto(true, List(WorkDayDto(1, "9:00", "18:00")))).isLeft)
    assert(WorkHours.validate(WorkHoursDto(true, List(WorkDayDto(1, "09:00", "24:30")))).isLeft)
  }

  test("WorkTime.isOpen: 本人のタイムゾーンの曜日と時刻で判定する. 使っていなければいつでも内") {
    val w = WorkHoursDto(true, List(WorkDayDto(1, "09:00", "18:00")))
    val tokyo = WorkTime.zone("Asia/Tokyo")
    // 2026-11-30 は月曜日
    assert(WorkTime.isOpen(w, tokyo, Instant.parse("2026-11-30T00:00:00Z"))) // 9:00
    assert(!WorkTime.isOpen(w, tokyo, Instant.parse("2026-11-29T23:59:00Z"))) // 8:59
    assert(!WorkTime.isOpen(w, tokyo, Instant.parse("2026-11-30T09:00:00Z"))) // 18:00 は外
    assert(!WorkTime.isOpen(w, tokyo, Instant.parse("2026-12-01T01:00:00Z"))) // 火曜日は休み
    assert(WorkTime.isOpen(w, WorkTime.zone("UTC"), Instant.parse("2026-11-30T09:00:00Z"))) // UTC なら 9:00
    assert(WorkTime.isOpen(w.copy(enabled = false), tokyo, Instant.parse("2026-12-01T01:00:00Z")))
    assertEquals(WorkTime.zone("でたらめ"), tokyo)
  }

  test("NotifyService.summarize: 同じ印は最新の1件にまとめ「ほか n 件」を添える. 古い順に並べる") {
    val t0 = Instant.parse("2026-12-01T00:00:00Z")
    val ms = NotifyService.summarize(List(
      push(t0, Some("a"), "a1"),
      push(t0.plusSeconds(10), Some("b"), "b1"),
      push(t0.plusSeconds(20), Some("a"), "a2"),
      push(t0.plusSeconds(30), None, "n1"),
      push(t0.plusSeconds(40), None, "n2")
    ))
    assertEquals(ms.map(_.title), List("b1", "a2", "n1", "n2"))
    assertEquals(ms.find(_.title == "a2").map(_.body), Some("本文\n（ほか 1 件）"))
    assertEquals(ms.find(_.title == "b1").map(_.body), Some("本文"))
  }

  test("営業時間外は溜め、営業時間に入ったら送る. 画面で読んだ分は送らない") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val xa = xaFixture()
      val hours = new WorkHoursStore(xa)
      val activity = new ActivityStore(xa)
      val pushStore = new PushStore(xa, None)
      val user = UUID.randomUUID()
      val endpoint = s"https://fcm.googleapis.com/fcm/send/test-$user"
      val auth = Base64.getUrlEncoder.withoutPadding.encodeToString(Array.fill[Byte](16)(7))
      def deferred = sql"select count(*) from push_deferred where user_id = $user".query[Int].unique.transact(xa)
      def waitDeferred(n: Int, left: Int = 50): IO[Int] =
        deferred.flatMap(c =>
          if c >= n || left == 0 then IO.pure(c) else IO.sleep(100.millis) *> waitDeferred(n, left - 1)
        )
      for {
        sent <- Ref[IO].of(List.empty[String])
        client = Client.fromHttpApp(HttpApp[IO](r => sent.update(_ :+ r.uri.renderString) *> Created()))
        svc = new PushService(pushStore, client, WebPush.generateKeys(), "mailto:test@example.com", "stui")
        _ <- sql"insert into app_user (id, sub, name) values ($user, ${"test:" + user}, ${"営業時間"})".update.run
          .transact(xa)
        _ <- pushStore.subscribe(user, Subscription(endpoint, WebPush.generateKeys().publicKey, auth), None)
        notifier =
          new NotifyService(activity, ApiConfig(Set.empty, false, "http://localhost"), 60, Some(svc), Some(hours))
        // 営業時間を使い、どの曜日も休み（いつでも営業時間外）
        _ <- hours.set(user, WorkHoursDto(true, Nil))
        _ <- notifier.send(NotificationKind.Channel, user, None, None, None, "一つ目", "a", "/c/1", mail = false)
        _ <- notifier.send(NotificationKind.Channel, user, None, None, None, "二つ目", "b", "/c/1", mail = false)
        _ <- notifier.send(NotificationKind.Mention, user, None, None, None, "読んだもの", "c", "/c/2", mail = false)
        n <- waitDeferred(3)
        _ = assertEquals(n, 3)
        s0 <- sent.get
        _ = assertEquals(s0, Nil)
        // 「読んだもの」を画面で読む
        read <- activity.list(user, Nil, false, None, 50).map(_.items.filter(_.title == "読んだもの").map(_.id))
        _ <- activity.markRead(user, read)
        // 営業時間外のあいだは送らない
        _ <- notifier.flushDeferred(Instant.now())
        s1 <- sent.get
        _ = assertEquals(s1, Nil)
        // 営業時間に入る（使わない設定 = いつでも内）: 同じ印の 2 件は 1 件にまとめて送り、読んだものは送らない
        _ <- hours.set(user, WorkHoursDto(false, Nil))
        _ <- notifier.flushDeferred(Instant.now())
        s2 <- sent.get
        _ = assertEquals(s2, List(endpoint))
        left <- deferred
        _ = assertEquals(left, 0)
        // 営業時間内に来たものは、すぐに送る
        _ <- notifier.send(NotificationKind.Channel, user, None, None, None, "すぐ", "d", "/c/1", mail = false)
        _ <- sent.get.flatMap(s => if s.size >= 2 then IO.unit else IO.sleep(100.millis)).replicateA_(30)
        s3 <- sent.get
        _ = assertEquals(s3.size, 2)
        w <- hours.get(user)
        _ = assertEquals(w._1.enabled, false)
      } yield ()
    }
  }

  test("画面を見ている間は送らない設定: 見ている間だけ送らず、見ていなければ送る. 既定は見ていても送る") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val xa = xaFixture()
      val hours = new WorkHoursStore(xa)
      val activity = new ActivityStore(xa)
      val pushStore = new PushStore(xa, None)
      val user = UUID.randomUUID()
      val endpoint = s"https://fcm.googleapis.com/fcm/send/test-$user"
      val auth = Base64.getUrlEncoder.withoutPadding.encodeToString(Array.fill[Byte](16)(7))
      val sent = Ref.unsafe[IO, Int](0)
      val client = Client.fromHttpApp(HttpApp[IO](_ => sent.update(_ + 1) *> Created()))
      val svc = new PushService(pushStore, client, WebPush.generateKeys(), "mailto:test@example.com", "stui")
      val notifier =
        new NotifyService(activity, ApiConfig(Set.empty, false, "http://localhost"), 60, Some(svc), Some(hours))
      // 通知して、送った数を数える（送るのは裏で行うので、届くのを少し待つ）
      def notifyAndCount(expect: Int): IO[Int] =
        notifier.send(NotificationKind.Channel, user, None, None, None, "t", "b", "/c/1", mail = false) *>
          sent.get.flatMap(n => if n >= expect then IO.unit else IO.sleep(100.millis)).replicateA_(30) *>
          IO.sleep(200.millis) *> sent.get
      for {
        _ <- sql"insert into app_user (id, sub, name) values ($user, ${"test:" + user}, ${"見ている"})".update.run
          .transact(xa)
        _ <- pushStore.subscribe(user, Subscription(endpoint, WebPush.generateKeys().publicKey, auth), None)
        p0 <- hours.pushPrefs(user)
        _ = assertEquals(p0, PushPrefsDto(true))
        // 既定: 見ていても送る
        _ <- hours.setViewing(user, true, 75)
        n1 <- notifyAndCount(1)
        _ = assertEquals(n1, 1)
        // 見ている間は送らない設定: 見ている間は送らない
        _ <- hours.setPushPrefs(user, PushPrefsReq(whileViewing = Some(false)))
        n2 <- notifyAndCount(2)
        _ = assertEquals(n2, 1)
        // 見ていない（画面を離れた）: 送る
        _ <- hours.setViewing(user, false, 75)
        n3 <- notifyAndCount(2)
        _ = assertEquals(n3, 2)
        // 知らせが途絶えて期限が過ぎた: 送る
        _ <- sql"update push_presence set viewing_until = now() - interval '1 second' where user_id = $user".update.run
          .transact(xa)
        n4 <- notifyAndCount(3)
        _ = assertEquals(n4, 3)
        // 設定を変えても、見ているかの記録は残る（逆も同じ）
        _ <- hours.setViewing(user, true, 75)
        p1 <- hours.pushPrefs(user)
        _ = assertEquals(p1, PushPrefsDto(false))
        q <- hours.quietNow(user)
        _ = assert(q)
      } yield ()
    }
  }

  test("BadgeMode: 数え方ごとの数と、数のない印") {
    assertEquals(BadgeMode.all.map(BadgeMode.count(_, 5, 2)), List(5, 5, 2, 0))
    assert(BadgeMode.dot(BadgeMode.BellUnread, unreadChannels = true))
    assert(!BadgeMode.dot(BadgeMode.Bell, unreadChannels = true))
    assert(!BadgeMode.dot(BadgeMode.BellUnread, unreadChannels = false))
  }

  test("画面の個人設定: 既定は Enter で送り、未読の数はベルと同じ. 入れた項目だけ変わり、ほかの人には響かない. プッシュの数も同じ数え方") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val xa = xaFixture()
      val hours = new WorkHoursStore(xa)
      val (a, b) = (UUID.randomUUID(), UUID.randomUUID())
      def add(u: UUID) =
        sql"insert into app_user (id, sub, name) values ($u, ${"test:" + u}, ${"設定"})".update.run.transact(xa)
      for {
        _ <- add(a) *> add(b)
        p0 <- hours.uiPrefs(a)
        _ = assertEquals(p0, UiPrefsDto(true, BadgeMode.Bell))
        _ <- hours.setUiPrefs(a, UiPrefsReq(enterSends = Some(false)))
        p1 <- hours.uiPrefs(a)
        _ = assertEquals(p1, UiPrefsDto(false, BadgeMode.Bell))
        _ <- hours.setUiPrefs(a, UiPrefsReq(badgeMode = Some(BadgeMode.Mentions)))
        p2 <- hours.uiPrefs(a)
        _ = assertEquals(p2, UiPrefsDto(false, BadgeMode.Mentions))
        // タブ機能: 既定は使わない. 入れた本人だけ変わり、ほかの項目は変わらない
        _ = assert(!p2.tabs)
        _ <- hours.setUiPrefs(a, UiPrefsReq(tabs = Some(true)))
        p3 <- hours.uiPrefs(a)
        _ = assertEquals(p3, UiPrefsDto(false, BadgeMode.Mentions, tabs = true))
        _ <- hours.setUiPrefs(a, UiPrefsReq(tabMax = Some(5)))
        p4 <- hours.uiPrefs(a)
        _ = assertEquals(p4, p3.copy(tabMax = Some(5)))
        pb <- hours.uiPrefs(b)
        _ = assertEquals(pb, UiPrefsDto(true, BadgeMode.Bell))
        // プッシュ通知に添える数: メンションと DM だけ（チャンネルの新着 1 件は数えない）
        activity = new ActivityStore(xa)
        notifier = new NotifyService(activity, ApiConfig(Set.empty, false, "http://localhost"), 60, None, Some(hours))
        _ <- activity.notify(a, NotificationKind.Mention, None, None, None, "m", "")
        _ <- activity.notify(a, NotificationKind.Channel, None, None, None, "c", "")
        m = sbirds.push.PushMessage("t", "b", "/")
        b1 <- notifier.withBadge(hours, a, m)
        _ = assertEquals(b1.badge, Some(1))
        _ <- hours.setUiPrefs(a, UiPrefsReq(badgeMode = Some(BadgeMode.Bell)))
        b2 <- notifier.withBadge(hours, a, m)
        _ = assertEquals(b2.badge, Some(2))
        _ <- hours.setUiPrefs(a, UiPrefsReq(badgeMode = Some(BadgeMode.Off)))
        b3 <- notifier.withBadge(hours, a, m)
        _ = assertEquals(b3.badge, Some(0))
        // 数のない印（ベル＋未読の印でベルが 0）
        _ <- hours.setUiPrefs(b, UiPrefsReq(badgeMode = Some(BadgeMode.BellUnread)))
        b4 <- notifier.withBadge(hours, b, m)
        _ = assertEquals(b4.badge, None)
      } yield ()
    }
  }
}
