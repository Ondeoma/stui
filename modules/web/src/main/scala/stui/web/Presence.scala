package stui.web

import io.circe.parser.decode
import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/**
 * オンラインと入力中の表示.
 *  - オンライン: サーバーが SSE の接続で決め、変わると presence で届く（つないだときは /api/presence で読む）.
 *    この画面で IdleMillis の間操作が無ければ離席を知らせる.
 *  - 入力中: 入力欄で打っている間 SendEveryMillis ごとに知らせ、ほかの人の分は typing で届く. ShowMillis 届かなければ消す.
 *    その人のメッセージが届いたときもすぐ消す.
 */
object Presence {

  private val IdleMillis = 10 * 60 * 1000
  private val SendEveryMillis = 3000
  private val ShowMillis = 6000

  val online: RV[Set[UUID]] = RV(Set.empty)
  val away: RV[Set[UUID]] = RV(Set.empty)

  /** (チャンネル, スレッド) → (人 → (名前, 消す時刻)). */
  private val typing: RV[Map[(UUID, Option[UUID]), Map[UUID, (String, Double)]]] = RV(Map.empty)

  /** アバターに付ける印のクラス（オンライン・離席・オフライン）. ボットには付けない. */
  def dot(u: UserBrief) = online.mapC(on =>
    if (u.bot) "pdot none"
    else if (on.contains(u.id)) "pdot on"
    else if (away.v.contains(u.id)) "pdot away"
    else "pdot off"
  )

  def title(u: UserBrief) = online.mapC(on =>
    if (on.contains(u.id)) "オンライン" else if (away.v.contains(u.id)) "離席中" else "オフライン"
  )

  /** 入力中の人の表示（「A さんが入力中…」「A さん・B さんが入力中…」「3 人が入力中…」. いなければ空）. */
  def typingLabel(channel: UUID, root: Option[UUID]) = typing.mapC { t =>
    val names = t.getOrElse((channel, root), Map.empty).values.map(_._1).toList.sorted
    names match {
      case Nil => ""
      case List(a) => s"$a さんが入力中…"
      case List(a, b) => s"$a さん・$b さんが入力中…"
      case ns => s"${ns.size} 人が入力中…"
    }
  }

  def load(): Unit = Api.presence().foreach(set)

  private def set(p: PresenceDto): Unit = {
    away := p.away.toSet
    online := p.online.toSet
  }

  def onPresence(data: String): Unit = decode[PresenceDto](data).foreach(set)

  def onTyping(data: String): Unit = decode[TypingDto](data).foreach { t =>
    val key = (t.channelId, t.rootId)
    val cur = typing.v.getOrElse(key, Map.empty)
    typing := typing.v.updated(key, cur.updated(t.userId, (t.userName, js.Date.now() + ShowMillis)))
  }

  /** 届いたメッセージの書き手の入力中を消す. */
  def onEvents(evs: List[ChatEventDto]): Unit = {
    val done =
      evs.filter(_.kind == EventKind.MessageCreated).flatMap(e => e.actorId.map(a => (e.channelId, e.rootId, a)))
    if (done.nonEmpty)
      typing := done.foldLeft(typing.v) { case (m, (c, r, a)) =>
        m.get((c, r)).fold(m)(us => m.updated((c, r), us - a))
      }
  }

  private var lastSent: Map[(UUID, Option[UUID]), Double] = Map.empty

  /** 入力欄で打ったとき（空になったら送らない）. 同じ所へは SendEveryMillis に 1 回だけ知らせる. */
  def typed(channel: UUID, root: Option[UUID]): Unit = {
    val now = js.Date.now()
    if (lastSent.get((channel, root)).forall(now - _ >= SendEveryMillis)) {
      lastSent = lastSent.filter(now - _._2 < SendEveryMillis).updated((channel, root), now)
      Api.typing(channel, root)
    }
  }

  /** 送ったら、次に打ったときはすぐ知らせる. */
  def sent(channel: UUID, root: Option[UUID]): Unit = lastSent = lastSent - ((channel, root))

  private var lastInput = js.Date.now()
  private var reportedActive: Option[Boolean] = None

  private def report(): Unit = if (Store.me.v.isDefined) {
    val active = js.Date.now() - lastInput < IdleMillis
    if (!reportedActive.contains(active)) {
      reportedActive = Some(active)
      Api.presenceActive(active)
    }
  }

  /** 操作の見張りと、入力中の表示の期限切れの片付けを始める（ログインした後に 1 回）. */
  def start(): Unit = {
    List("pointerdown", "keydown", "wheel", "touchstart", "focus").foreach(ev =>
      dom.window.addEventListener(
        ev,
        (_: dom.Event) => { lastInput = js.Date.now(); if (reportedActive.contains(false)) report() }
      )
    )
    dom.window.setInterval(() => report(), 30000)
    dom.window.setInterval(
      () => {
        val now = js.Date.now()
        val next = typing.v.map((k, us) => k -> us.filter(_._2._2 > now)).filter(_._2.nonEmpty)
        if (next != typing.v) typing := next
      },
      1000
    )
    report()
  }
}
