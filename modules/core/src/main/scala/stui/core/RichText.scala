package stui.core

import io.circe.Json
import sbirds.shared.{Html, MarkdownParse, RichDoc}

import stui.shared.QuoteText

import java.util.UUID

/** 引用した元のメッセージ。name は書き手の表示名、head は本文の頭、whole は本文の平文。 */
final case class QuoteSource(name: String, head: String, whole: String)

/** 本文（Tiptap の JSON 文書）の変換（sbirds-lib の RichDoc に、チャンネルへのリンクと Slack の書き方を足したもの）。 */
object RichText extends RichDoc {

  /** チャンネルへのリンク（#開発）。 */
  override protected val atoms: Map[String, RichDoc.Atom] = Map(
    "channelMention" -> RichDoc.Atom(
      html = n =>
        attr(n, "id").as[String].toOption.flatMap(uuidOpt).map(i =>
          s"""<a class="channel-ref" href="/c/$i">${Html.escape(channelLabel(n))}</a>"""
        ),
      text = channelLabel
    )
  )

  private def channelLabel(n: Json): String = "#" + attr(n, "label").as[String].getOrElse("")

  /** "r:channel"（チャンネルの全員）・"r:here"。 */
  override protected val groupRoles: Set[String] = Set("r:channel", "r:here")

  /** 本文に埋め込んだ添付の画像の ID（src が /api/files/{ID}/…）。 */
  def fileIds(doc: Json): Set[UUID] = {
    val Re = """^/api/files/([0-9a-fA-F-]{36})(?:/.*)?$""".r
    def go(n: Json): List[UUID] =
      (if tpe(n) == "image" then
         attr(n, "src").as[String].toOption.collect { case Re(id) => id }.flatMap(uuidOpt).toList
       else Nil) ++
        nodes(n.hcursor).flatMap(go)
    go(doc).toSet
  }

  // ------------------------------------------------------------------ 本文の中の引用（ほかのメッセージの一部）

  /** 引用の枠が指すメッセージ（attrs の quote）。ふつうの引用なら None。 */
  private def quoteOf(n: Json): Option[UUID] =
    if tpe(n) == "blockquote" then attr(n, "quote").as[String].toOption.flatMap(uuidOpt) else None

  override protected def blockquoteAttrs(n: Json): String =
    quoteOf(n).fold("") { id =>
      s""" data-quote="$id" data-name="${Html.escape(attr(n, "name").as[String].getOrElse(""))}""""
    }

  /** 本文の中で引用しているメッセージの ID。 */
  def quoteIds(doc: Json): Set[UUID] =
    quoteOf(doc).toSet ++ nodes(doc.hcursor).flatMap(quoteIds)

  /** メッセージにつながった引用の枠を f で置き換える（None なら取り除く）。 */
  private def mapQuotes(n: Json)(f: (UUID, Json) => Option[Json]): Json =
    if quoteIds(n).isEmpty then n
    else
      n.mapObject(_.add(
        "content",
        Json.fromValues(nodes(n.hcursor).flatMap(c => quoteOf(c).fold(Option(mapQuotes(c)(f)))(f(_, c))))
      ))

  private def quoteNode(attrs: Option[Json], content: List[Json]): Json =
    Json.fromFields(List("type" -> Json.fromString("blockquote")) ++ attrs.map("attrs" -> _) :+
      ("content" -> Json.fromValues(content)))

  /**
   * 保存する前に、引用の枠を確かめる。元のメッセージ（sources は ID → 本文の平文）に無い文字なら、つながりを外してふつうの引用にする
   * （言っていないことを、その人の発言に見せない）。引用の前後の空の段落（書くために入力欄に入れたもの）は取り除く。
   */
  def linkQuotes(doc: Json, sources: Map[UUID, String]): Json =
    if quoteIds(doc).isEmpty then doc
    else {
      val linked = (n: Json) => quoteOf(n).isDefined
      val blank = (n: Json) => tpe(n) == "paragraph" && nodes(n.hcursor).isEmpty
      val top = nodes(doc.hcursor).toVector
      val kept = top.zipWithIndex.collect {
        case (n, i) if !(blank(n) && (top.lift(i - 1).exists(linked) || top.lift(i + 1).exists(linked))) => n
      }
      mapQuotes(doc.mapObject(_.add("content", Json.fromValues(kept)))) { (id, n) =>
        val ok = sources.get(id).exists(QuoteText.within(_, toPlain(n)))
        Some(quoteNode(Option.when(ok)(Json.obj("quote" -> Json.fromString(id.toString))), nodes(n.hcursor)))
      }
    }

  /** 見せるときに、引用の枠に今の書き手の名前を付ける。元が消えていれば中身を出さず、直されて選んだところが無くなっていれば元の頭を出す。 */
  def showQuotes(doc: Json)(source: UUID => Option[QuoteSource]): Json =
    mapQuotes(doc) { (id, n) =>
      def text(s: String) = nodes(fromPlain(s).hcursor)
      Some(source(id).fold(quoteNode(None, text("（引用したメッセージは削除されました）"))) { q =>
        val same = QuoteText.within(q.whole, toPlain(n))
        quoteNode(
          Some(Json.obj("quote" -> Json.fromString(id.toString), "name" -> Json.fromString(q.name))),
          if same then nodes(n.hcursor) else text(q.head)
        )
      })
    }

  /** 書いた人自身の文字（検索・通知・一覧の見本に使う。ほかのメッセージの引用は除く）。引用しか無ければ、その文字。 */
  def ownText(doc: Json): String =
    List(toPlain(mapQuotes(doc)((_, _) => None)), toPlain(doc)).find(_.nonEmpty).getOrElse("")

  /** 引用を「引用: 名前「…」」と書いた平文（AI が読むとき、書いた人の言葉と区別できるように）。showQuotes を通したものを渡す。 */
  def markedText(doc: Json): String =
    toPlain(mapQuotes(doc) { (id, n) =>
      val name = attr(n, "name").as[String].getOrElse("")
      Some(fromPlain(s"[引用: $name「${toPlain(n).replaceAll("\\s+", " ")}」（id=$id）]"))
    })

  /** Markdown として読む長さの上限（Webhook・連携サービスから大きすぎる本文が来ても、処理に時間をかけない）。 */
  val MaxMarkdown = 100000

  /**
   * Markdown（API・MCP・Webhook などで受け取る本文）を本文の JSON にする。ブロック（表・区切り線・入れ子のリストなど）は
   * sbirds-lib の MarkdownParse で読み、行内は Slack の <URL|文字> も読む inlines で読む。
   */
  override def fromMarkdown(md: String): Json =
    MarkdownParse.doc(md.take(MaxMarkdown), inline = s => inlines(s).toVector)

  /**
   * **太字**・*斜体*・~~取り消し~~・`コード`・[文字](URL)・<URL|文字>（Slack の書き方）・URL だけ解釈する。
   * 記号の前の `\`（CommonMark のバックスラッシュエスケープ）は、記号を記法ではなく文字として扱う。
   */
  private def inlines(s: String): List[Json] = inlineRuns(hideEscapes(s))

  /** エスケープした記号を置き換える文字の範囲（私用領域。記法の正規表現に当たらないようにする）。 */
  private val EscBase = 0xe000

  private def isAsciiPunct(c: Char): Boolean = c >= '!' && c <= '~' && !c.isLetterOrDigit

  private def isHidden(c: Char): Boolean = c >= (EscBase + '!') && c <= (EscBase + '~')

  /** `\記号` を私用領域の1文字に置き換える。コード(`…`)の中はそのまま残す（CommonMark と同じ）。 */
  private def hideEscapes(s: String): String = {
    val b = new StringBuilder
    var i = 0
    while i < s.length do {
      val c = s(i)
      if c == '\\' && i + 1 < s.length && isAsciiPunct(s(i + 1)) then {
        b.append((EscBase + s(i + 1)).toChar); i += 2
      } else if c == '`' then {
        val run = s.indexWhere(_ != '`', i) match { case -1 => s.length - i; case j => j - i }
        val delim = "`" * run
        // 同じ長さの ` の並びで閉じるところまで（閉じなければ ` はただの文字）。
        // 探す範囲はコードの正規表現と同じく 2000 文字までにし、閉じない ` が続いても処理時間が2乗に伸びないようにする
        val w = s.substring(i, math.min(s.length, i + run + 2001 + run))
        var k = w.indexOf(delim, run)
        while k >= 0 && k + run < w.length && w(k + run) == '`' do
          k = w.indexOf(delim, w.indexWhere(_ != '`', k) match { case -1 => w.length; case j => j })
        if k < 0 then { b.append(delim); i += run }
        else { b.append(w.substring(0, k + run)); i += k + run }
      } else { b.append(c); i += 1 }
    }
    b.toString
  }

  /** 置き換えた文字を戻す。inCode ならコードの中なので `\` も残す。 */
  private def showEscapes(s: String, inCode: Boolean = false): String =
    if !s.exists(isHidden) then s
    else s.flatMap(c => if isHidden(c) then (if inCode then "\\" else "") + (c - EscBase).toChar else c.toString)

  private def inlineRuns(s: String): List[Json] = {
    // 繰り返しに上限を付け、閉じない記号が続いても処理時間が入力の2乗に伸びないようにする
    val re =
      """(\*\*[^*]{1,2000}\*\*|~~[^~]{1,2000}~~|`[^`]{1,2000}`|\[[^\[\]]{1,500}\]\([^)\s]{1,2000}\)|<https?://[^<>|\s]{1,2000}(?:\|[^<>]{1,500})?>|https?://[^\s<>()]{1,2000}|\*[^*\s][^*]{0,2000}\*)""".r
    val out = List.newBuilder[Json]
    var pos = 0
    def plain(t: String, marks: List[Json] = Nil) =
      if t.nonEmpty then {
        val inCode = marks.exists(m => m.hcursor.get[String]("type").contains("code"))
        out += Json.obj(("type" -> Json.fromString("text")) :: ("text" -> Json.fromString(showEscapes(t, inCode))) ::
          (if marks.isEmpty then Nil else List("marks" -> Json.fromValues(marks)))*)
      }
    def mark(t: String) = Json.obj("type" -> Json.fromString(t))
    // 太字・取り消しの中のリンクなども解釈する（中の文字に印を足す）
    def nested(inner: String, m: Json): Unit =
      inlineRuns(inner).foreach { n =>
        val ms = n.hcursor.downField("marks").focus.flatMap(_.asArray).map(_.toList).getOrElse(Nil)
        out += n.mapObject(_.add("marks", Json.fromValues(m :: ms)))
      }
    re.findAllMatchIn(s).foreach { m =>
      plain(s.substring(pos, m.start))
      val x = m.matched
      if x.startsWith("**") then nested(x.drop(2).dropRight(2), mark("bold"))
      else if x.startsWith("~~") then nested(x.drop(2).dropRight(2), mark("strike"))
      else if x.startsWith("`") then plain(x.drop(1).dropRight(1), List(mark("code")))
      else if x.startsWith("<") then {
        val inner = x.drop(1).dropRight(1)
        val href = inner.takeWhile(_ != '|')
        val label = if inner.contains('|') then inner.dropWhile(_ != '|').drop(1) else href
        plain(
          label,
          List(Json.obj(
            "type" -> Json.fromString("link"),
            "attrs" -> Json.obj("href" -> Json.fromString(showEscapes(href)))
          ))
        )
      } else if x.startsWith("http") then
        plain(
          x,
          List(Json.obj(
            "type" -> Json.fromString("link"),
            "attrs" -> Json.obj("href" -> Json.fromString(showEscapes(x)))
          ))
        )
      else if x.startsWith("[") then {
        val label = x.drop(1).takeWhile(_ != ']')
        val href = x.dropWhile(_ != '(').drop(1).dropRight(1)
        plain(
          label,
          List(Json.obj(
            "type" -> Json.fromString("link"),
            "attrs" -> Json.obj("href" -> Json.fromString(showEscapes(href)))
          ))
        )
      } else plain(x.drop(1).dropRight(1), List(mark("italic")))
      pos = m.end
    }
    plain(s.substring(pos))
    out.result()
  }
}
