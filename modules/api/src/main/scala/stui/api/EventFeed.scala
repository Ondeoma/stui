package stui.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import cats.effect.std.Queue
import sbirds.db.{GapCursor, SeenWindow}
import stui.core.*
import stui.db.*
import stui.shared.{PresenceDto, TypingDto}
import io.circe.syntax.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * 変更の配信（SSE）。各ノードが0.5秒ごとに新しい変更履歴と通知を DB で確かめ、そのノードにつないでいる画面へ知らせる
 * （ノードどうしの連絡は不要。DB がどのノードの変更も持っているため）。
 * 接続ごとに上限付きのキューを持ち、あふれたら捨てる（受け取らない接続があっても、ほかの人への配信を止めない。
 * 画面は次の知らせで /api/changes から追いつく）。ユーザーごとの接続数にも上限がある。
 * 別のノードの書き込みが番号の順にコミットされるとは限らないので、変更履歴は読み位置（GapCursor）のすき間も読み直し、
 * 通知は直近の NotifyWindow の間のものを読み直して、初めてのものだけを配る（取りこぼさない）。
 */
final class EventFeed private (messages: MessageStore,
                               activity: ActivityStore,
                               subs: Ref[IO, Map[Long, (UUID, Queue[IO, FeedItem])]],
                               perUser: Ref[IO, Map[UUID, Int]],
                               ids: Ref[IO, Long]) {

  private val MaxPerUser = 20

  /** 通知を読み直す窓（これより長くかかったトランザクションの通知は、画面の定期の読み直しで追いつく）。 */
  private val NotifyWindow = 60.seconds

  /** 届ける。本人宛て（通知・取り決め）は本人の接続だけに入れる（変更はチャンネルの顔ぶれを接続の側で見るので全部に）。 */
  private def publish(item: FeedItem): IO[Unit] = {
    val to = item match {
      case FeedItem.Notified(u) => Some(u)
      case FeedItem.Signal(u, _) => Some(u)
      case _: FeedItem.Changed | _: FeedItem.Presence | _: FeedItem.Typing => None
    }
    subs.get.flatMap(_.values.toList.traverse_((u, q) => q.tryOffer(item).whenA(to.forall(_ == u))))
  }

  def loop: IO[Nothing] =
    messages.latestEvent.flatMap { start =>
      def step(cursor: GapCursor, notified: SeenWindow[UUID]): IO[(GapCursor, SeenWindow[UUID])] =
        for {
          evs <- messages.eventsAfter(cursor.last, cursor.pending)
          now <- IO.realTime.map(_.toMillis)
          (nextCursor, fresh) = cursor.advance(evs.map(_._1), now)
          _ <- evs.filter(e => fresh.contains(e._1)).traverse_((id, c, u, k) => publish(FeedItem.Changed(c, id, u, k)))
          ns <- activity.notifiedWithin(NotifyWindow)
          (nextNotified, freshNs) = notified.advance(ns.map(_._1), now)
          _ <- ns.filter(n => freshNs.contains(n._1)).map(_._2).distinct.traverse_(u => publish(FeedItem.Notified(u)))
        } yield (nextCursor, nextNotified)
      def go(cursor: GapCursor, notified: SeenWindow[UUID]): IO[Nothing] =
        IO.sleep(500.millis) *> step(cursor, notified).handleErrorWith(e =>
          sbirds.observe.Log.report(ErrorCode.EventFeedFailed, e.toString, e).as((cursor, notified))
        )
          .flatMap((c, n) => go(c, n))
      // 起動前の通知は配らない（窓の中にあるものを配り済みにしておく）
      (activity.notifiedWithin(NotifyWindow), IO.realTime.map(_.toMillis)).flatMapN((ns, now) =>
        go(GapCursor(start), SeenWindow[UUID](NotifyWindow.toMillis).advance(ns.map(_._1), now)._1)
      )
    }

  /**
   * ボイスチャンネルの取り決め（SDP・ICE の候補）を配る。0.15秒ごとに最近15秒の行を読み、まだ配っていないものを宛先の人の画面へ送る
   * （番号は書き込みの確定の順と前後することがあるため、番号で区切らず、配った番号を30秒覚えておく）。
   * ボイスチャンネルに誰もいない間は、取り決めも無いので読まない（1秒ごとに、誰かいるかだけを確かめる）。
   */
  def signalLoop(voice: VoiceStore): IO[Nothing] = {
    def read(seen: Map[Long, Long], now: Long): IO[Map[Long, Long]] =
      voice.recentSignals(15).flatMap { rows =>
        val fresh = rows.filterNot(r => seen.contains(r.id))
        fresh.traverse_(r => publish(FeedItem.Signal(r.toUser, VoiceSignals.json(r)))).as(
          (seen ++ fresh.map(_.id -> now)).filter(_._2 > now - 30000)
        )
      }
    def go(seen: Map[Long, Long], active: Boolean, checkedAt: Long): IO[Nothing] =
      IO.sleep(if active then 150.millis else 1.second) *> IO.monotonic.map(_.toMillis).flatMap { now =>
        val recheck = now - checkedAt >= 1000
        (if recheck then voice.anyone else IO.pure(active)).flatMap(act =>
          (if act then read(seen, now) else IO.pure(seen.filter(_._2 > now - 30000)))
            .map(next => (next, act, if recheck then now else checkedAt))
        ).handleErrorWith(e =>
          sbirds.observe.Log.report(ErrorCode.VoiceSignalFeedFailed, e.toString, e).as((seen, active, checkedAt))
        )
      }.flatMap((s, a, c) => go(s, a, c))
    // 起動前の行は配らない
    (voice.recentSignals(30), IO.monotonic.map(_.toMillis)).tupled
      .handleError(_ => (Nil, 0L))
      .flatMap((rows, now) => go(rows.map(_.id -> now).toMap, active = true, checkedAt = 0L))
  }

  /**
   * オンラインと入力中の印を配る（ノードどうしの連絡は DB の表で行う）。
   *  - 0.5 秒ごと: 最近 TypingSeconds 秒の入力中の印を読み、新しいもの（同じ人・チャンネル・スレッドで時刻が進んだもの）を配る。
   *  - 20 秒ごと: このノードに SSE でつないでいる人の印を延ばす。
   *  - 10 秒ごと: オンラインの人を読み、前と変わっていれば全員に配る。
   *  - 10 分ごと: 古い印を消す。
   */
  def presenceLoop(store: PresenceStore): IO[Nothing] = {
    type Key = (UUID, UUID, Option[UUID])
    def typing(seen: Map[Key, java.time.Instant]): IO[Map[Key, java.time.Instant]] =
      store.typingWithin(PresenceFeed.TypingSeconds).flatMap { rows =>
        val fresh = rows.filter(r => seen.get((r.userId, r.channelId, r.rootId)).forall(_.isBefore(r.at)))
        fresh.traverse_(r => publish(FeedItem.Typing(TypingDto(r.channelId, r.rootId, r.userId, r.userName))))
          .as(rows.map(r => (r.userId, r.channelId, r.rootId) -> r.at).toMap)
      }
    def online(last: Option[PresenceDto]): IO[Option[PresenceDto]] =
      store.online(PresenceFeed.OnlineSeconds).flatMap { rows =>
        val now = PresenceDto(rows.collect { case (u, true) => u }, rows.collect { case (u, false) => u })
        publish(FeedItem.Presence(now.asJson.noSpaces)).whenA(!last.contains(now)).as(Some(now))
      }
    def go(tick: Long, seen: Map[Key, java.time.Instant], last: Option[PresenceDto]): IO[Nothing] =
      IO.sleep(500.millis) *>
        {
          val touch = subs.get.flatMap(m => store.touch(m.values.map(_._1).toList)).whenA(tick % 40 == 0)
          val purge = store.purge.whenA(tick % 1200 == 600)
          (touch *> purge *> typing(seen), if tick % 20 == 0 then online(last) else IO.pure(last)).tupled
        }.handleErrorWith(e =>
          sbirds.observe.Log.report(ErrorCode.PresenceFeedFailed, e.toString, e).as((seen, last))
        ).flatMap((s, l) => go(tick + 1, s, l))
    // 起動前の入力中の印は配らない
    store.typingWithin(PresenceFeed.TypingSeconds).handleError(_ => Nil)
      .flatMap(rows => go(0L, rows.map(r => (r.userId, r.channelId, r.rootId) -> r.at).toMap, None))
  }

  /** 購読する。接続が多すぎれば None。 */
  def subscribe(user: UUID): IO[Option[Stream[IO, FeedItem]]] =
    perUser.modify { m =>
      val n = m.getOrElse(user, 0)
      if n >= MaxPerUser then (m, false) else (m.updated(user, n + 1), true)
    }.flatMap {
      case false => IO.pure(None)
      case true =>
        val release = perUser.update(m => m.get(user).fold(m)(n => if n <= 1 then m - user else m.updated(user, n - 1)))
        Some(Stream.bracket(
          (Queue.dropping[IO, FeedItem](1024), ids.getAndUpdate(_ + 1)).tupled.flatTap((q, id) =>
            subs.update(_ + (id -> (user -> q)))
          )
        )((_, id) => subs.update(_ - id) *> release).flatMap((q, _) => Stream.fromQueueUnterminated(q))).pure[IO]
    }
}

object EventFeed {
  def apply(messages: MessageStore, activity: ActivityStore): IO[EventFeed] =
    (
      Ref.of[IO, Map[Long, (UUID, Queue[IO, FeedItem])]](Map.empty),
      Ref.of[IO, Map[UUID, Int]](Map.empty),
      Ref.of[IO, Long](0L)
    )
      .mapN(new EventFeed(messages, activity, _, _, _))
}

/** オンライン・入力中の印の時間. */
object PresenceFeed {

  /** これより長く印が延びなければオフライン（ノードは 20 秒ごとに延ばす）. */
  val OnlineSeconds = 60

  /** 入力中の印を配る間（画面は入力している間 3 秒ごとに知らせ、6 秒届かなければ消す）. */
  val TypingSeconds = 8
}

/** 届ける取り決めの JSON（SSE の voice-signal）。 */
object VoiceSignals {
  def json(r: VoiceSignalRow): String = {
    import io.circe.syntax.*
    stui.shared.VoiceSignalDto(
      r.id,
      r.toConn,
      r.fromConn,
      io.circe.parser.parse(r.data).getOrElse(io.circe.Json.Null)
    ).asJson.noSpaces
  }
}
