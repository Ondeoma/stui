// メッセージのリッチテキストエディタ（Tiptap）の、stui だけの部分（チャンネルへのリンク・Enter での送信）。共通の部分は editor-base.js。
// ツールバー・候補の一覧・ファイルの選択などの画面は Scala.js（modules/web の Editor.scala）が作り、
// window.stuiEditor.create(area, opts) で作ったエディタを、戻り値の run・isActive などで操作する。
import { textblockTypeInputRule } from '@tiptap/core'
import Mention from '@tiptap/extension-mention'
import { PluginKey } from '@tiptap/pm/state'
import { createBaseEditor } from './editor-base.js'

/** 貼った画像の初めの幅（大きい画像は IMAGE_WIDTH に縮める。小さいものと、読めなかったものはそのまま）。ハンドルで変えられる。 */
const IMAGE_WIDTH = 360
function initialWidth(src) {
  return new Promise((resolve) => {
    const img = new window.Image()
    const done = (w) => { clearTimeout(timer); resolve(w) }
    const timer = setTimeout(() => done(null), 5000)
    img.onload = () => done(img.naturalWidth > IMAGE_WIDTH ? IMAGE_WIDTH : null)
    img.onerror = () => done(null)
    img.src = src
  })
}

/** チャンネルへのリンク（#名前）。保存するのは id（チャンネルの ID）と label（名前）。 */
const channelMention = (opts) => Mention.extend({ name: 'channelMention' }).configure({
  HTMLAttributes: { class: 'channel-ref' },
  renderText: ({ node }) => `#${node.attrs.label}`,
  renderHTML: ({ node }) => ['a', { class: 'channel-ref', href: `/c/${node.attrs.id}` }, `#${node.attrs.label}`],
  suggestion: {
    char: '#',
    pluginKey: new PluginKey('skChannel'),
    items: ({ query }) => opts.channels(query),
    render: opts.popup('該当するチャンネルがありません'),
  },
})

/**
 * エディタを作る。opts は createBaseEditor のものに加えて:
 * { onArrowUp(), enterSubmit(bool), enterSends() => bool, channels(query) => Promise<[項目]> | null, popupOpen() => bool }
 */
export function createEditor(area, opts) {
  // チャットの入力欄（enterSubmit）は Enter で送り、Shift+Enter で改行する（コードブロック・候補の一覧の中は除く）。
  // enterSends() が false を返す間は、Enter・Shift+Enter は既定のまま（改行）にし、Mod+Enter だけで送る
  const enterSends = () => !opts.enterSends || opts.enterSends()
  // 日本語の入力の変換中の Enter は送らない
  let composing = false
  area.addEventListener('compositionstart', () => { composing = true })
  area.addEventListener('compositionend', () => { setTimeout(() => { composing = false }, 0) })

  let editor = null
  /** 本文の画像が min 枚以上あれば、本文から抜いて JSON で返す（下に小さく並べる. 元に戻す操作・変更の通知には残さない）。 */
  const takeImages = (min) => {
    const found = []
    editor.state.doc.descendants((node, pos) => { if (node.type.name === 'image') found.push({ node, pos }) })
    if (found.length < min) return []
    const tr = editor.state.tr
    found.slice().reverse().forEach(({ node, pos }) => tr.delete(pos, pos + node.nodeSize))
    editor.view.dispatch(tr.setMeta('addToHistory', false).setMeta('skSilent', true))
    return found.map(({ node }) => node.toJSON())
  }

  const base = createBaseEditor(area, opts, {
    onCreate: (e) => { editor = e },
    extensions: opts.channels ? [channelMention(opts)] : [],
    // 行の先頭で ``` を打った時点でコードブロックにする（既定は ``` の後に空白が要り、チャットでは Enter で送られてしまう）。
    // 日本語の入力で打った全角の ｀｀｀ も同じに扱う。言語は、ブロックの上の一覧で選ぶ
    codeBlock: {
      addInputRules() {
        return [textblockTypeInputRule({ find: /^(?:```|｀｀｀)$/, type: this.type })]
      },
    },
    imageAttrs: async (r) => ({ width: await initialWidth(r.url) }),
    // 段落の分割（既定の Enter）より先に動かす。候補の一覧（Suggestion）は popupOpen で避ける
    keyPriority: 1000,
    keys: (submit) => (opts.enterSubmit ? {
      Enter: ({ editor }) => {
        if (!enterSends() || opts.popupOpen() || composing) return false
        if (editor.isActive('codeBlock')) return false
        return submit()
      },
      'Shift-Enter': ({ editor }) => {
        if (!enterSends() || editor.isActive('codeBlock')) return false
        if (editor.isActive('listItem') || editor.isActive('taskItem')) return editor.commands.splitListItem(editor.isActive('taskItem') ? 'taskItem' : 'listItem')
        return editor.commands.first(({ commands }) => [() => commands.newlineInCode(), () => commands.splitBlock()])
      },
      ...(opts.onArrowUp ? { ArrowUp: ({ editor }) => (editor.isEmpty ? (opts.onArrowUp(), true) : false) } : {}),
    } : {}),
  })
  return { ...base, takeImages }
}
