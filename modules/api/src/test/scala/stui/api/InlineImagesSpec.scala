package stui.api

import io.circe.Json
import io.circe.parser.parse
import stui.shared.InlineImages

/** 本文の画像を抜いて、下に並べるための部品（InlineImages）. 本物の変換（RichText）と合わせて確かめる. */
class InlineImagesSpec extends munit.FunSuite {

  private def p(t: String) = s"""{"type":"paragraph"${
      if (t.isEmpty) "" else s""","content":[{"type":"text","text":"$t"}]"""
    }}"""
  private def img(n: String, alt: String) = s"""{"type":"image","attrs":{"src":"/api/files/$n","alt":"$alt"}}"""
  private def json(s: String): Json = parse(s).toOption.get
  private def doc(nodes: String*): Json = json(s"""{"type":"doc","content":[${nodes.mkString(",")}]}""")

  test("HTML から画像を抜く. 前後の空の段落も除き、ほかの空行は残す") {
    val html = stui.core.RichText.toHtml(
      doc(
        p("a"),
        p(""),
        p("b"),
        p(""),
        img("1", "x > y.png"),
        p(""),
        img("2", "z.png"),
        p("c"),
        img("3", "w.png"),
        p("")
      )
    )
    assertEquals(InlineImages.tags(html).size, 3)
    assert(InlineImages.tags(html).head.contains("x &gt; y.png"))
    assertEquals(InlineImages.strip(html), "<p>a</p><p></p><p>b</p><p>c</p>")
    assertEquals(InlineImages.strip("<p>a</p><p></p>"), "<p>a</p><p></p>")
  }

  test("文書の末尾に画像を足す. 末尾の空の段落は除く") {
    val images = List(json(img("1", "a")), json(img("2", "b")))
    assertEquals(InlineImages.append(doc(p("a"), p("")), images), doc(p("a"), img("1", "a"), img("2", "b")))
    assertEquals(InlineImages.append(doc(p("")), images), doc(img("1", "a"), img("2", "b")))
    assertEquals(InlineImages.append(doc(p("a"), p("")), Nil), doc(p("a"), p("")))
  }
}
