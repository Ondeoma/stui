package stui.api

import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import stui.core.*
import stui.db.*
import stui.shared.{EventKind, TypingDto}

import java.util.UUID
import scala.concurrent.duration.*

/** 画面に知らせる出来事（チャンネルの変更、ユーザーへの通知）。 */
enum FeedItem {

  /** チャンネルの変更（userId はメンバーの変更の対象の人、kind は EventKind）。 */
  case Changed(
    channelId: UUID,
    eventId: Long,
    userId: Option[UUID],
    kind: String)
  case Notified(
    userId: UUID)

  /** ボイスチャンネルの取り決め（data は VoiceSignalDto の JSON）。 */
  case Signal(
    userId: UUID,
    data: String)

  /** オンラインの人が変わった（全員に送る. data は PresenceDto の JSON）。 */
  case Presence(
    data: String)

  /** 入力中（チャンネルの顔ぶれを接続の側で見て、本人以外へ送る）。 */
  case Typing(
    typing: TypingDto)
}

final class StreamRoutes(feed: EventFeed,
                         channels: ChannelStore,
                         voice: VoiceStore,
                         val sessions: SessionAuth,
                         val access: ChannelAccess)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {

    /**
     * 画面への知らせ。参加しているチャンネル（と watch で指定した見ている公開チャンネル）に変更があれば change、
     * 自分への通知があれば notify を送る。届いたら画面が /api/changes で中身を取りに行く。
     * ボイスチャンネルの取り決めは voice-signal で中身ごと送る（つなぎ直しても取りこぼさないよう、最初に最近15秒の分も送る。画面は番号で重複を除く）。
     */
    case req @ GET -> Root / "api" / "stream" => getStream(req)
  }

  private def getStream(req: Request[IO]): IO[Response[IO]] =
    authed(req) { s =>
      val watch = param(req, "watch").flatMap(uuidOpt)
      watch.fold(IO.pure(Right(()): Either[AppError, Unit]))(c => access.channel(s, c, Need.Read).map(_.void)).flatMap {
        case Left(f) => fail(f)
        case _ =>
          feed.subscribe(s.user.id).flatMap {
            case None => err(ErrorCode.TooManyStreams)
            case Some(feedItems) =>
              (
                channels.memberChannelIds(s.user.id).flatMap(Ref.of[IO, Set[UUID]](_)),
                Ref.of[IO, Boolean](true)
              ).flatMapN {
                (member, watchable) =>
                  val events = feedItems.evalMapFilter {
                    case FeedItem.Changed(c, id, u, kind) =>
                      // 自分が参加・退出したら、参加しているチャンネルを読み直す
                      val refresh = if u.contains(s.user.id) then
                        channels.memberChannelIds(s.user.id).flatMap(member.set)
                      else IO.unit
                      // watch のチャンネルは、つないだときに見られることを確かめてある。その後に設定（公開・非公開）が変わったときと、
                      // 自分が参加・退出したときだけ見られるかを確かめ直す（変更のたびに DB は引かない）。見られなくなったら知らせない
                      val recheck =
                        if watch.contains(c) && (kind == EventKind.ChannelUpdated || u.contains(s.user.id)) then
                          access.channel(s, c, Need.Read).flatMap(r => watchable.set(r.isRight))
                        else IO.unit
                      (refresh *> recheck) *> (member.get, watchable.get).mapN((ms, w) =>
                        Option.when(ms.contains(c) || (w && watch.contains(c)) || u.contains(s.user.id))(
                          sse("change", Json.obj("latest" -> id.asJson, "channel" -> c.asJson))
                        )
                      )
                    case FeedItem.Notified(u) => IO.pure(Option.when(u == s.user.id)(sse("notify", Json.obj())))
                    case FeedItem.Signal(u, data) => IO.pure(Option.when(u == s.user.id)(signal(data)))
                    case FeedItem.Presence(data) =>
                      IO.pure(Some(ServerSentEvent(data = Some(data), eventType = Some("presence"))))
                    case FeedItem.Typing(t) =>
                      (member.get, watchable.get).mapN((ms, w) =>
                        Option.when(t.userId != s.user.id &&
                          (ms.contains(t.channelId) || (w && watch.contains(t.channelId))))(
                          sse("typing", t.asJson)
                        )
                      )
                  }
                  val recent = Stream.evalSeq(voice.recentSignals(15, Some(s.user.id)).handleError(_ => Nil))
                    .map(r => signal(VoiceSignals.json(r)))
                  // 接続が切られないよう 20 秒ごとに空の行を送る
                  val ping = Stream.awakeEvery[IO](20.seconds).as(ServerSentEvent(comment = Some("ping")))
                  // ログアウト・ユーザーの無効化・キーの失効の後は流し続けない（1分ごとに確かめて切る）
                  val revoked = Stream.awakeEvery[IO](60.seconds).evalMap(_ => sessions.fromRequest(req).map(_.isEmpty))
                  val body =
                    (Stream.emit(ServerSentEvent(retry = Some(5.seconds), comment = Some("hello"))) ++ recent ++
                      events.merge(ping)).interruptWhen(revoked)
                  Ok(body.through(s =>
                    Stream.bracket(sbirds.observe.Metrics.upDown("stui.sse.connections", 1))(_ =>
                      sbirds.observe.Metrics.upDown("stui.sse.connections", -1)
                    ) >> s
                  ))
                    .map(_.putHeaders("Cache-Control" -> "no-cache", "X-Accel-Buffering" -> "no"))
              }
          }
      }
    }

  private def signal(data: String): ServerSentEvent =
    ServerSentEvent(data = Some(data), eventType = Some("voice-signal"))

  private def sse(kind: String, data: Json): ServerSentEvent =
    ServerSentEvent(data = Some(data.noSpaces), eventType = Some(kind))

}
