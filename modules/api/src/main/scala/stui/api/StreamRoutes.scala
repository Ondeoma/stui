package stui.api

import sbirds.http.Sse
import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import stui.core.*
import stui.db.*
import stui.shared.{EventKind, ReadMarkDto, TypingDto}

import java.util.UUID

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

  /** 既読が進んだ（参加している人へ送る）。 */
  case Read(
    mark: ReadMarkDto)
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
                          Sse.event("change", Json.obj("latest" -> id.asJson, "channel" -> c.asJson))
                        )
                      )
                    case FeedItem.Notified(u) => IO.pure(Option.when(u == s.user.id)(Sse.event("notify")))
                    case FeedItem.Signal(u, data) => IO.pure(Option.when(u == s.user.id)(signal(data)))
                    case FeedItem.Presence(data) =>
                      IO.pure(Some(Sse.raw("presence", data)))
                    case FeedItem.Typing(t) =>
                      (member.get, watchable.get).mapN((ms, w) =>
                        Option.when(t.userId != s.user.id &&
                          (ms.contains(t.channelId) || (w && watch.contains(t.channelId))))(
                          Sse.event("typing", t.asJson)
                        )
                      )
                    case FeedItem.Read(r) =>
                      member.get.map(ms => Option.when(ms.contains(r.channelId))(Sse.event("read", r.asJson)))
                  }
                  val recent = Stream.evalSeq(voice.recentSignals(15, Some(s.user.id)).handleError(_ => Nil))
                    .map(r => signal(VoiceSignals.json(r)))
                  // recent は購読と並べて読む（読み終わってから購読すると、その間に来た取り決めを取りこぼす. 重なりは画面が番号で除く）
                  IO.pure(Sse.response("stui.sse.connections", sessions.fromRequest(req).map(_.isDefined))(
                    events.mergeHaltL(recent)
                  ))
              }
          }
      }
    }

  private def signal(data: String): ServerSentEvent = Sse.raw("voice-signal", data)

}
