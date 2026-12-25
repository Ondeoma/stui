<script lang="scala">
import stui.web.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.scalajs.js

// 本文の一部を選ぶと出る「引用」のボタン. 押すと、選んだところだけを引用する（入力欄に入る. 続けていくつでも）.
// メッセージの一覧の中に 1 つ置く. find は一覧にあるメッセージを ID で探す.
case class Props(find: UUID => Option[MessageDto], onQuote: QuoteDto => Unit = _ => ())

case class State(quote: RV[Option[QuoteDto]] = RV(None), style: RV[String] = RV(""), root: ElementRef[dom.HTMLElement] = ElementRef(),
                 off: RV[() => Unit] = RV(() => ()))

def initState() = State()

val Gap = 6.0
val Height = 34.0

/** 選んだところと、それを含むメッセージ. 本文に無い文字（リンクの表示名など）が混ざるときは None. */
def picked(props: Props, box: dom.Element, sel: dom.Selection): Option[QuoteDto] =
  for {
    node <- Option(sel.getRangeAt(0).startContainer)
    el <- Option(node match { case e: dom.Element => e; case n => n.parentNode }).collect { case e: dom.Element => e }
    rich <- Option(el.closest(".rich")) if box.contains(rich) && el.closest("[contenteditable=true]") == null
    msg <- Option(rich.closest("[id^='msg-']"))
    id <- scala.util.Try(UUID.fromString(msg.id.stripPrefix("msg-"))).toOption
    m <- props.find(id)
    text <- QuoteText.clean(sel.toString) if QuoteText.within(Fmt.plain(m.html, Int.MaxValue), text)
  } yield Quotes.of(m, Some(text))

def element(s: State): Option[dom.HTMLElement] = { var r = Option.empty[dom.HTMLElement]; s.root.foreach(e => r = Some(e)); r }

def update(s: State, props: Props): Unit = {
  val sel = dom.window.getSelection()
  val box = element(s).map(_.parentElement)
  val q = if (sel == null || sel.isCollapsed || sel.rangeCount == 0) None else box.flatMap(picked(props, _, sel))
  q.zip(box).foreach { case (_, b) =>
    val r = sel.getRangeAt(0).getBoundingClientRect()
    val frame = b.getBoundingClientRect()
    // スマホは選んだところの上に OS のメニューが出るので、下に置く
    val touch = dom.window.matchMedia("(pointer: coarse)").matches
    val above = r.top - Height - Gap
    val top = if (!touch && above >= frame.top) above else math.min(r.bottom + Gap + (if (touch) 18 else 0), frame.bottom - Height - Gap)
    val left = math.min(math.max((r.left + r.right) / 2, frame.left + 60), frame.right - 60)
    s.style := s"top: ${top}px; left: ${left}px"
  }
  s.quote := q
}

def mounted(s: State, props: Props): Unit = {
  var down = false
  var timer = 0
  def later(): Unit = { dom.window.clearTimeout(timer); timer = dom.window.setTimeout(() => if (!down) update(s, props), 120) }
  val handlers = List[(String, js.Function1[dom.Event, Unit])](
    // 選んでいる最中（押している間）は出さない
    "pointerdown" -> (e => if (!element(s).exists(_.contains(e.target.asInstanceOf[dom.Node]))) { down = true; s.quote := None }),
    "pointerup" -> (_ => { down = false; later() }),
    "pointercancel" -> (_ => { down = false; later() }),
    "selectionchange" -> (_ => later()),
    "scroll" -> (_ => if (s.quote.v.isDefined) { s.quote := None; later() })
  )
  handlers.foreach { case (t, h) => dom.document.addEventListener(t, h, true) }
  s.off := (() => { dom.window.clearTimeout(timer); handlers.foreach { case (t, h) => dom.document.removeEventListener(t, h, true) } })
}

def unmounted(s: State): Unit = s.off.v()

def pick(s: State, props: Props): Unit = s.quote.v.foreach { q =>
  s.quote := None
  dom.window.getSelection().removeAllRanges()
  props.onQuote(q)
}
</script>

<template>
  <span ref="s.root" class="sq">
    <button v-if="s.quote.mapC(_.isDefined)" type="button" class="sqb" :style="s.style" title="選んだところを引用して返信" @pointerdown.prevent="()" @mousedown.prevent="()"
      @click="pick(s, props)"><span class="ico ico-reply"></span> 引用</button>
  </span>
</template>

<style scoped>
.sq { display: contents; }
.sqb { position: fixed; z-index: 300; transform: translateX(-50%); height: 34px; gap: .3rem; padding: 0 .7rem; font-size: .84rem; font-weight: 600;
  background: var(--bg); color: var(--fg); border: 1px solid var(--line); border-radius: 8px; box-shadow: var(--shadow); white-space: nowrap; }
.sqb .ico { color: var(--accent); }
</style>
