package stui.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import sbirds.db.FeedLoop
import sbirds.http.FeedHub
import stui.core.*
import stui.db.*
import stui.shared.{PresenceDto, TypingDto}
import io.circe.syntax.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * 変更の配信（SSE）。0.5秒ごとに新しい変更履歴と通知を DB で確かめ（FeedLoop）、つないでいる画面へ知らせる（FeedHub）。
 * あふれて捨てた分は、画面が次の知らせで /api/changes から追いつく。
 */
final class EventFeed private (messages: MessageStore, activity: ActivityStore, hub: FeedHub[FeedItem]) {

  /** 届ける。本人宛て（通知・取り決め）は本人の接続だけに入れる（変更はチャンネルの顔ぶれを接続の側で見るので全部に）。 */
  private def publish(item: FeedItem): IO[Unit] = item match {
    case FeedItem.Notified(u) => hub.publishTo(u, item)
    case FeedItem.Signal(u, _) => hub.publishTo(u, item)
    case _: FeedItem.Changed | _: FeedItem.Presence | _: FeedItem.Typing | _: FeedItem.Read => hub.publish(item)
  }

  def loop: IO[Nothing] =
    FeedLoop.run(500.millis, messages.latestEvent, messages.eventsAfter, _._1, activity.notifiedWithin)(
      _.traverse_((id, c, u, k) => publish(FeedItem.Changed(c, id, u, k))),
      _.traverse_(u => publish(FeedItem.Notified(u))),
      e => sbirds.observe.Log.report(ErrorCode.EventFeedFailed, e.toString, e)
    )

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
   * オンライン・入力中・既読の印を配る（ノードどうしの連絡は DB の表で行う）。
   *  - 0.5 秒ごと: 最近 TypingSeconds 秒の入力中の印を読み、新しいもの（同じ人・チャンネル・スレッドで時刻が進んだもの）を配る。
   *    既読が進んだ印も同じように読み、位置が進んだものを配る。
   *  - 20 秒ごと: このノードに SSE でつないでいる人の印を延ばす。
   *  - 10 秒ごと: オンラインの人を読み、前と変わっていれば全員に配る。
   *  - 10 分ごと: 古い印を消す。
   */
  def presenceLoop(store: PresenceStore): IO[Nothing] = {
    type Key = (UUID, UUID, Option[UUID])
    def reads(seen: Map[Key, Long]): IO[Map[Key, Long]] =
      store.readsWithin(PresenceFeed.TypingSeconds).flatMap { rows =>
        val now = rows.map(r => (r.userId, r.channelId, r.rootId) -> r.seq).toMap
        rows.filterNot(r => seen.get((r.userId, r.channelId, r.rootId)).contains(r.seq))
          .traverse_(r => publish(FeedItem.Read(r))).as(now)
      }
    def typing(seen: Map[Key, java.time.Instant]): IO[Map[Key, java.time.Instant]] =
      store.typingWithin(PresenceFeed.TypingSeconds).flatMap { rows =>
        val fresh = rows.filter(r => seen.get((r.userId, r.channelId, r.rootId)).forall(_.isBefore(r.at)))
        fresh.traverse_(r => publish(FeedItem.Typing(TypingDto(r.channelId, r.rootId, r.userId, r.userName))))
          .as(rows.map(r => (r.userId, r.channelId, r.rootId) -> r.at).toMap)
      }
    def online(last: Option[PresenceDto]): IO[Option[PresenceDto]] =
      store.snapshot(PresenceFeed.OnlineSeconds).flatMap { now =>
        publish(FeedItem.Presence(now.asJson.noSpaces)).whenA(!last.contains(now)).as(Some(now))
      }
    def go(tick: Long,
           seen: Map[Key, java.time.Instant],
           read: Map[Key, Long],
           last: Option[PresenceDto]): IO[Nothing] =
      IO.sleep(500.millis) *>
        {
          val touch = hub.users.flatMap(us => store.touch(us.toList)).whenA(tick % 40 == 0)
          val purge = store.purge.whenA(tick % 1200 == 600)
          (touch *> purge *> typing(seen), reads(read), if tick % 20 == 0 then online(last) else IO.pure(last)).tupled
        }.handleErrorWith(e =>
          sbirds.observe.Log.report(ErrorCode.PresenceFeedFailed, e.toString, e).as((seen, read, last))
        ).flatMap((s, r, l) => go(tick + 1, s, r, l))
    // 起動前の入力中・既読の印は配らない
    (
      store.typingWithin(PresenceFeed.TypingSeconds).handleError(_ => Nil),
      store.readsWithin(PresenceFeed.TypingSeconds).handleError(_ => Nil)
    ).flatMapN((ts, rs) =>
      go(
        0L,
        ts.map(r => (r.userId, r.channelId, r.rootId) -> r.at).toMap,
        rs.map(r => (r.userId, r.channelId, r.rootId) -> r.seq).toMap,
        None
      )
    )
  }

  /** 購読する。接続が多すぎれば None。 */
  def subscribe(user: UUID): IO[Option[Stream[IO, FeedItem]]] = hub.subscribe(user)
}

object EventFeed {
  def apply(messages: MessageStore, activity: ActivityStore): IO[EventFeed] =
    FeedHub[FeedItem]().map(new EventFeed(messages, activity, _))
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
