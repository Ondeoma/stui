package stui.shared

import io.circe.{Decoder, Encoder}

/**
 * タブ機能（個人設定 UiPrefsDto.tabs）の 1 つのタブ. id は開いた順の番号（並べ替えても変わらない）.
 * path は今の場所（/c/<チャンネル>・/c/<チャンネル>/t/<スレッド>・/activity など. クエリ付き）.
 * anchor・offset は切り替える前のスクロールの位置（一番上に見えていたメッセージの要素の id と、その上端の位置）. 一番下なら None.
 */
final case class TabItem(id: Int, path: String, anchor: Option[String] = None, offset: Double = 0)
  derives Encoder.AsObject, Decoder

/**
 * 開いているタブ（並び順）と今のタブ. 画面の上部のタブの列に出す. 端末ごとに覚える（画面の側の Tabs）.
 * 同じ会話（チャンネル・DM. その中のスレッドも同じ）のタブは 1 つだけにする.
 */
final case class TabList(tabs: List[TabItem] = Nil, current: Int = 0) derives Encoder.AsObject, Decoder {

  def active: Option[TabItem] = tabs.find(_.id == current)

  private def nextId: Int = tabs.map(_.id).maxOption.fold(1)(_ + 1)

  /**
   * path に移ったとき. 同じ会話のタブがあればそのタブに移る（path も新しくする. メッセージの位置まで動かすため）.
   * 無ければ、newTab のとき・一覧（アクティビティ・保存など）から会話を開いたときは今のタブの右に足し、それ以外は今のタブを置き換える.
   */
  def visit(path: String, newTab: Boolean): TabList = {
    val k = TabList.key(path)
    tabs.find(t => TabList.key(t.path) == k) match {
      case Some(t) => copy(tabs = tabs.map(x => if (x.id == t.id) x.copy(path = path) else x), current = t.id)
      case None =>
        active match {
          case Some(a) if !newTab && !(TabList.isList(a.path) && TabList.isConversation(path)) =>
            copy(tabs = tabs.map(x => if (x.id == a.id) TabItem(a.id, path) else x))
          case _ =>
            val t = TabItem(nextId, path)
            val i = tabs.indexWhere(_.id == current)
            val at = if (i < 0) tabs.length else i + 1
            TabList(tabs.take(at) ++ List(t) ++ tabs.drop(at), t.id).limited
        }
    }
  }

  /** 今のタブの場所を書き換える（画面の中で URL だけ変えたとき. 例: スレッドを開いた・閉じた）. 別の会話になるなら何もしない. */
  def touch(path: String): TabList = active match {
    case Some(a) if a.path != path && TabList.key(a.path) == TabList.key(path) =>
      copy(tabs = tabs.map(x => if (x.id == a.id) x.copy(path = path) else x))
    case _ => this
  }

  /** タブを閉じる. 今のタブなら右（無ければ左）のタブに移る. */
  def close(id: Int): TabList = {
    val i = tabs.indexWhere(_.id == id)
    if (i < 0) this
    else {
      val rest = tabs.filterNot(_.id == id)
      val cur = if (current != id) current else rest.lift(i).orElse(rest.lift(i - 1)).fold(0)(_.id)
      TabList(rest, cur)
    }
  }

  /** タブ id を before の前に動かす（None なら最後）. */
  def move(id: Int, before: Option[Int]): TabList = tabs.find(_.id == id) match {
    case None => this
    case Some(t) =>
      val rest = tabs.filterNot(_.id == id)
      val i = before.map(b => rest.indexWhere(_.id == b)).filter(_ >= 0).getOrElse(rest.length)
      copy(tabs = rest.take(i) ++ List(t) ++ rest.drop(i))
  }

  /** 移る前のスクロールの位置を覚える. */
  def remember(id: Int, anchor: Option[String], offset: Double): TabList =
    copy(tabs = tabs.map(x => if (x.id == id) x.copy(anchor = anchor, offset = offset) else x))

  def select(id: Int): TabList = if (tabs.exists(_.id == id)) copy(current = id) else this

  /** 多すぎるときは、今のタブ以外の左から閉じる. */
  private def limited: TabList =
    if (tabs.length <= TabList.Max) this
    else {
      val drop = tabs.filterNot(_.id == current).take(tabs.length - TabList.Max).map(_.id).toSet
      copy(tabs = tabs.filterNot(t => drop(t.id)))
    }

  /** 読み込んだものを整える（壊れた場所・同じ会話の重なりを除き、今のタブが無ければ先頭にする）. */
  def clean: TabList = {
    val ok = tabs.filter(t => t.path.startsWith("/") && !t.path.startsWith("//"))
      .foldLeft(List.empty[TabItem])((acc, t) =>
        if (acc.exists(x => x.id == t.id || TabList.key(x.path) == TabList.key(t.path))) acc else acc :+ t
      )
    val l = TabList(ok, current)
    (if (ok.exists(_.id == current)) l else l.copy(current = ok.headOption.fold(0)(_.id))).limited
  }
}

object TabList {

  /** 開いておけるタブの数. */
  val Max = 30

  private val Conversation = "^/c/([0-9a-fA-F-]{36})(/.*)?$".r

  private def pathOnly(path: String): String = path.takeWhile(c => c != '?' && c != '#')

  /** 同じタブで開くものの鍵（チャンネルの中のスレッドは同じ会話）. */
  def key(path: String): String = pathOnly(path) match {
    case Conversation(id, _) => "c:" + id.toLowerCase
    case p => p.stripSuffix("/") match { case "" => "/"; case x => x }
  }

  /** 会話（チャンネル・DM・スレッド）か. */
  def isConversation(path: String): Boolean = key(path).startsWith("c:")

  /** 一覧の画面（ここから開いた会話は新しいタブで開く）. */
  val Lists: Set[String] = Set("/activity", "/threads", "/saved", "/reminders", "/drafts", "/search", "/browse")

  def isList(path: String): Boolean = Lists(key(path))

  /** チャンネルの id（会話のタブのとき）. */
  def channelId(path: String): Option[String] = key(path) match {
    case k if k.startsWith("c:") => Some(k.drop(2))
    case _ => None
  }

  /** スレッドを開いているか. */
  def isThread(path: String): Boolean = pathOnly(path).matches("^/c/[0-9a-fA-F-]{36}/t/.+")

  /** 会話でないタブの名前. */
  def label(path: String): String = key(path) match {
    case "/activity" => "🔔 アクティビティ"
    case "/threads" => "🧵 スレッド"
    case "/saved" => "🔖 保存済み"
    case "/reminders" => "⏰ リマインダー"
    case "/drafts" => "✏️ 下書き"
    case "/search" => "🔍 検索"
    case "/browse" => "📚 チャンネルを探す"
    case "/settings" => "⚙️ 個人設定"
    case "/admin" => "🛠 管理"
    case "/" => "🏠 ホーム"
    case k if k.startsWith("/m/") => "💬 メッセージ"
    case k => k
  }
}
