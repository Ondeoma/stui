package stui.web

import io.circe.parser.decode
import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/** 1 件のメッセージの、読んだ人とまだの人（書いた本人・ボット・後から参加した人は、どちらにも入れない）. */
final case class ReadState(read: List[UserBrief], unread: List[UserBrief]) {
  def total: Int = read.size + unread.size
}

/**
 * 既読の表示. 開いているチャンネル・スレッドのメンバーごとの既読の位置を読んでおき、進むと SSE の read で届く.
 * メッセージごとの人数は、位置（seq）と比べて画面で数える.
 */
object Reads {

  private type Key = (UUID, Option[UUID])

  private val marks: RV[Map[Key, List[ReaderDto]]] = RV(Map.empty)

  /** 開いている画面の数（同じチャンネルを 2 か所で開いていることがある）. */
  private var opened: Map[Key, Int] = Map.empty

  def open(channel: UUID, root: Option[UUID] = None): Unit = {
    val k = (channel, root)
    opened = opened.updated(k, opened.getOrElse(k, 0) + 1)
    load(k)
  }

  def close(channel: UUID, root: Option[UUID] = None): Unit = {
    val k = (channel, root)
    opened.getOrElse(k, 0) match {
      case n if n > 1 => opened = opened.updated(k, n - 1)
      case _ => opened = opened - k; marks := marks.v - k
    }
  }

  /** 顔ぶれが変わったとき・つなぎ直したときに読み直す. */
  def reload(channel: Option[UUID] = None): Unit =
    opened.keys.filter(k => channel.forall(_ == k._1)).foreach(load)

  /** 参加していないチャンネルでは読めない（表示しない）. */
  private def load(k: Key): Unit =
    Api.reads(k._1, k._2).foreach(rs => if (opened.contains(k)) marks := marks.v.updated(k, rs))

  /** 続けて届く分は、まとめて画面に出す. */
  private var pending: List[ReadMarkDto] = Nil

  def onRead(data: String): Unit = decode[ReadMarkDto](data).foreach { r =>
    if (opened.contains((r.channelId, r.rootId))) {
      if (pending.isEmpty) dom.window.setTimeout(() => flush(), 200)
      pending = r :: pending
    }
  }

  private def flush(): Unit = {
    val seqs = pending.groupMapReduce(r => ((r.channelId, r.rootId), r.userId))(_.seq)(math.max)
    pending = Nil
    marks := marks.v.map((k, rs) =>
      k -> rs.map(r => seqs.get((k, r.user.id)).filter(_ > r.seq).fold(r)(s => r.copy(seq = s)))
    )
  }

  /** メッセージの既読. 出さないもの（参加・退出などの知らせ、削除したもの、ほかに読む人がいないもの）は None. */
  def of(m: MessageDto) = marks.mapC { all =>
    if (m.deleted || m.kind == "system") None
    else {
      val inChannel = m.rootId.isEmpty || m.alsoChannel
      val lists = List(Option.when(inChannel)((m.channelId, None)), m.rootId.map(r => (m.channelId, Some(r))))
        .flatten.flatMap(all.get)
      lists.headOption.flatMap { first =>
        val at = m.createdAt.toEpochMilli
        val done = lists.flatten.filter(_.seq >= m.seq).map(_.user.id).toSet
        val (read, unread) = first
          .filter(r => !m.author.exists(_.id == r.user.id) && r.joinedAt.toEpochMilli <= at)
          .map(_.user).partition(u => done(u.id))
        Option.when(read.nonEmpty || unread.nonEmpty)(ReadState(read, unread))
      }
    }
  }
}
