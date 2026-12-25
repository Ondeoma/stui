package stui.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import stui.shared.*

/** 返信で引用. */
object Quotes {

  /** 元のメッセージを開く（一覧の中で飛べない画面のとき）. */
  def open(q: QuoteDto): Unit = Router.go(s"/m/${q.id}")

  /** 引用するメッセージの見本（入力欄の上に出す）. excerpt は一部だけを引用するときの、選んだところ. */
  def of(m: MessageDto, excerpt: Option[String] = None): QuoteDto = QuoteDto(
    m.id,
    m.rootId,
    m.alsoChannel,
    m.props.hcursor.get[String]("username").toOption.orElse(m.author.map(_.name)).getOrElse(""),
    List(Fmt.plain(m.html, 200), m.attachments.map(_.fileName).mkString(" ")).find(_.trim.nonEmpty).getOrElse("（画像）"),
    m.createdAt,
    m.deleted,
    excerpt
  )
}
