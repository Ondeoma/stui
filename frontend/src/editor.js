// メッセージのリッチテキストエディタ（Tiptap）の、stui だけの部分（チャンネルへのリンク・Enter での送信）。共通の部分は editor-base.js。
// ツールバー・候補の一覧・ファイルの選択などの画面は Scala.js（modules/web の Editor.scala）が作り、
// window.stuiEditor.create(area, opts) で作ったエディタを、戻り値の run・isActive などで操作する。
import { Extension, textblockTypeInputRule } from '@tiptap/core'
import Mention from '@tiptap/extension-mention'
import { Plugin, PluginKey, TextSelection } from '@tiptap/pm/state'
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

/** 引用の枠。ほかのメッセージの引用なら、枠を外す「×」を付ける。 */
function quoteView(node, view, getPos) {
  const id = node.attrs.quote
  const dom = document.createElement('blockquote')
  let contentDOM = dom
  if (id) {
    dom.dataset.quote = id
    dom.dataset.name = node.attrs.name || ''
    contentDOM = document.createElement('div')
    const x = document.createElement('button')
    x.type = 'button'
    x.className = 'sk-quote-x'
    x.contentEditable = 'false'
    x.title = '引用をやめる'
    x.textContent = '×'
    x.addEventListener('mousedown', (e) => e.preventDefault())
    x.addEventListener('click', () => {
      const pos = getPos()
      const { doc, tr, schema } = view.state
      // 引用と一緒に入れた、下の空の行も取り除く
      const below = doc.nodeAt(pos + doc.nodeAt(pos).nodeSize)
      const blank = below && below.type === schema.nodes.paragraph && below.content.size === 0
      const end = pos + doc.nodeAt(pos).nodeSize + (blank ? below.nodeSize : 0)
      const all = pos === 0 && end === doc.content.size
      view.dispatch(all ? tr.replaceWith(pos, end, schema.nodes.paragraph.create()) : tr.delete(pos, end))
      view.focus()
    })
    dom.append(contentDOM, x)
  }
  return {
    dom,
    contentDOM,
    update: (n) => n.type === node.type && n.attrs.quote === id,
    ignoreMutation: (m) => m.type !== 'selection' && !contentDOM.contains(m.target),
  }
}

/** ほかのメッセージの一部の引用（いくつでも本文に入れられる）。保存するのは quote（メッセージの ID）で、name は見せるときにサーバーが付ける。 */
const messageQuote = Extension.create({
  name: 'messageQuote',
  addGlobalAttributes() {
    return [{
      types: ['blockquote'],
      attributes: {
        quote: {
          default: null,
          parseHTML: (el) => el.getAttribute('data-quote'),
          renderHTML: (a) => (a.quote ? { 'data-quote': a.quote } : {}),
        },
        name: {
          default: null,
          parseHTML: (el) => el.getAttribute('data-name'),
          renderHTML: (a) => (a.quote ? { 'data-name': a.name || '' } : {}),
        },
      },
    }]
  },
  addProseMirrorPlugins() {
    return [new Plugin({ props: { nodeViews: { blockquote: quoteView } } })]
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

  // まだ触っていない入力欄（読み込んだ下書き）には、末尾に入れる
  let touched = false
  area.addEventListener('focusin', () => { touched = true })
  /** ほかのメッセージの一部を引用の枠にして入れる。空の行ならそこに、書いている行ならその下に入れ、枠の下の行に続きを書けるようにする。 */
  const insertQuote = (id, name, lines) => {
    const { doc, schema, selection, tr } = editor.state
    const index = touched ? Math.min(selection.$from.index(0), doc.childCount - 1) : doc.childCount - 1
    const block = doc.child(index)
    let from = 0
    for (let i = 0; i < index; i += 1) from += doc.child(i).nodeSize
    const to = from + block.nodeSize
    const { paragraph, blockquote } = schema.nodes
    const blank = (n) => !!n && n.type === paragraph && n.content.size === 0
    const quote = blockquote.create({ quote: id, name }, lines.map((l) => paragraph.create(null, schema.text(l))))
    // 引用のすぐ下の空の行は、返事を書く所として残す
    const start = blank(block) && !(index > 0 && doc.child(index - 1).type === blockquote) ? from : to
    const next = index + 1 < doc.childCount && blank(doc.child(index + 1))
    tr.replaceWith(start, to, next ? [quote] : [quote, paragraph.create()])
    tr.setSelection(TextSelection.create(tr.doc, start + quote.nodeSize + 1))
    editor.view.dispatch(tr.scrollIntoView())
    editor.view.focus()
  }

  const base = createBaseEditor(area, opts, {
    onCreate: (e) => { editor = e },
    extensions: [messageQuote, ...(opts.channels ? [channelMention(opts)] : [])],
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
  return { ...base, takeImages, insertQuote }
}
