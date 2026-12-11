<script lang="scala">
import stui.web.*

// キー操作と書式の一覧（ヘッダの「？」か Ctrl+/ で開く）. キーの表記は端末に合わせる（Mac なら Cmd）.
case class State(tab: RV[String] = RV(Store.dialog.v.stripPrefix("help:")))

def initState() = State()

def close(): Unit = Store.dialog := ""

/** 見出しと、（キー, 説明）の並び. 送信・改行のキーは、今の設定のものだけを出す. */
def shortcuts = Keys.enterSends.mapC(enterSends => List[(String, List[(String, String)])](
  "画面全体" -> List(
    "Ctrl+K" -> "検索欄に移る",
    "Ctrl+/" -> "この一覧を開く・閉じる",
    "Ctrl+Shift+M" -> "マイクのオン・オフ（ボイスチャンネルに入っている間）",
    "Ctrl+Shift+D" -> "スピーカーのオン・オフ（ボイスチャンネルに入っている間）"
  ),
  "入力欄" -> ((if (enterSends) List("Enter" -> "送信", "Shift+Enter" -> "改行")
                else List("Ctrl+Enter" -> "送信", "Enter" -> "改行")) ++ List(
    "↑" -> "入力欄が空のとき、自分の直前のメッセージを編集する",
    "Esc" -> "編集をやめる・一覧やダイアログを閉じる",
    "@" -> "メンションの候補を出す",
    "#" -> "チャンネルの候補を出す",
    "/" -> "挿入のメニューを出す（見出し・表・ファイルなど）"
  )),
  "書式" -> List(
    "Ctrl+B" -> "太字",
    "Ctrl+I" -> "斜体",
    "Ctrl+U" -> "下線",
    "Ctrl+Shift+S" -> "取り消し線",
    "Ctrl+E" -> "インラインのコード",
    "Ctrl+Alt+C" -> "コードブロック",
    "Ctrl+Shift+B" -> "引用",
    "Ctrl+Shift+8" -> "箇条書き",
    "Ctrl+Shift+7" -> "番号付きリスト",
    "Ctrl+Shift+9" -> "ToDo",
    "Ctrl+Z" -> "元に戻す",
    "Ctrl+Shift+Z" -> "やり直す"
  )
))

/** （打つもの, なるもの, 補足）. */
def formats: List[(String, String, String)] = List(
  ("**文字**", "太字", ""),
  ("*文字*", "斜体", "_文字_ でも"),
  ("~~文字~~", "取り消し線", ""),
  ("`文字`", "インラインのコード", ""),
  ("```", "コードブロック", "行の先頭で打つ（全角の ｀｀｀ でも）。中では Enter で改行。言語は上の一覧で選ぶ"),
  ("# / ## / ###", "見出し", "行の先頭で、# の後に空白"),
  ("> ", "引用", "行の先頭で"),
  ("- / * ", "箇条書き", "行の先頭で"),
  ("1. ", "番号付きリスト", "行の先頭で"),
  ("[ ] / [x] ", "ToDo（チェックボックス）", "行の先頭で"),
  ("---", "区切り線", "行の先頭で"),
  ("https://…", "リンク", "URL を打つか貼ると、自動でリンクになる"),
  ("@名前", "メンション", "候補から選ぶ"),
  ("#名前", "チャンネルへのリンク", "候補から選ぶ"),
  ("/", "挿入のメニュー", "見出し・表・ファイルなど")
)

def tabCls(s: State, t: String) = s.tab.mapC(x => if (x == t) "tab active" else "tab")
</script>

<template>
  <Modal :onClose="_ => close()" :wide="true">
    <div class="head">
      <button :class='tabCls(s, "keys")' @click='s.tab := "keys"'>⌨ ショートカット</button>
      <button :class='tabCls(s, "format")' @click='s.tab := "format"'>✎ 書式の入力</button>
      <span class="grow"></span>
      <button class="ghost" title="閉じる" @click="close()">✕</button>
    </div>
    <div v-if='s.tab.mapC(_ == "keys")' class="body">
      <section v-for="g in shortcuts">
        <h3>{{ g._1 }}</h3>
        <table>
          <tr v-for="k in g._2"><td class="k"><kbd>{{ Keys.label(k._1) }}</kbd></td><td>{{ k._2 }}</td></tr>
        </table>
      </section>
      <p class="muted small">Enter で送るか改行するかは、「個人設定」の「画面の表示」で切り替えられます。</p>
    </div>
    <div v-if='s.tab.mapC(_ == "format")' class="body">
      <p class="muted small">メッセージの入力欄で、次のように打つと書式になります。ツールバー（Aa）からも選べます。</p>
      <table>
        <tr><th>打つもの</th><th>なるもの</th><th>補足</th></tr>
        <tr v-for="f in formats"><td class="k"><code>{{ f._1 }}</code></td><td>{{ f._2 }}</td><td class="muted small">{{ f._3 }}</td></tr>
      </table>
    </div>
  </Modal>
</template>

<style scoped>
.head { display: flex; align-items: center; gap: .3rem; margin-bottom: .6rem; border-bottom: 1px solid var(--line); padding-bottom: .4rem; }
.tab { border: none; background: none; padding: .35rem .7rem; border-radius: 7px; font-weight: 600; color: var(--muted); }
.tab.active { background: var(--accent-weak); color: var(--accent); }
.body { max-height: 70vh; overflow-y: auto; }
h3 { font-size: .9rem; margin: .8rem 0 .3rem; }
table { border-collapse: collapse; width: 100%; font-size: .88rem; }
td, th { padding: .3rem .5rem; border-bottom: 1px solid var(--line); text-align: left; vertical-align: top; }
th { font-size: .78rem; color: var(--muted); font-weight: 600; }
.k { white-space: nowrap; width: 10rem; }
kbd { font-family: inherit; font-size: .8rem; border: 1px solid var(--line); border-bottom-width: 2px; border-radius: 5px; padding: .05rem .4rem; background: var(--card); }
code { font-size: .82rem; background: var(--card); border: 1px solid var(--line); border-radius: 4px; padding: .05rem .35rem; white-space: pre; }
</style>
