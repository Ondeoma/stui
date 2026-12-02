package stui.api

import sbirds.db.*
import sbirds.push.{PushService, PushStore, Subscription, WebPush}
import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import munit.CatsEffectSuite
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
class WorkHoursSpec extends CatsEffectSuite {

  private val cfg: Option[DbConfig] = sys.env.get("TEST_DATABASE_URL").map(url =>
    DbConfig(url, sys.env.getOrElse("TEST_DATABASE_USER", "stui"), sys.env.getOrElse("TEST_DATABASE_PASSWORD", "stui"))
  )

  private val xaFixture = ResourceSuiteLocalFixture(
    "xa",
    cfg.fold(Resource.eval(IO.raiseError[doobie.Transactor[IO]](new RuntimeException("no db"))))(c =>
      Resource.eval(Database.migrate(c)) *> Database.transactor(c)
    )
  )

  override def munitFixtures = if cfg.isDefined then List(xaFixture) else Nil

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
    if cfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val xa = xaFixture()
      val hours = new WorkHoursStore(xa)
      val activity = new ActivityStore(xa)
      val pushStore = new PushStore(xa)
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
}
