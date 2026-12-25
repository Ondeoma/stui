package stui.api

import stui.shared.*

/** タブ機能のタブの並び（TabList）. 画面の側で使う決まりを確かめる. */
class TabListSpec extends munit.FunSuite {

  private val a = "/c/00000000-0000-0000-0000-00000000000a"
  private val b = "/c/00000000-0000-0000-0000-00000000000b"
  private val c = "/c/00000000-0000-0000-0000-00000000000c"

  test("同じ会話（スレッド・メッセージの位置を含む）は同じ鍵. 会話でない画面は path") {
    assertEquals(TabList.key(a), TabList.key(a + "/t/x?m=1"))
    assertNotEquals(TabList.key(a), TabList.key(b))
    assertEquals(TabList.key("/activity?x=1"), "/activity")
    assertEquals(
      TabList.threadOf(a + "/t/00000000-0000-0000-0000-00000000000F?m=1"),
      Some("00000000-0000-0000-0000-00000000000f")
    )
    assertEquals(TabList.threadOf(a + "?m=1"), None)
  }

  test("ふつうに移ると今のタブを置き換え、newTab なら右に足す. 同じ会話のタブがあればそこに移る") {
    val l1 = TabList().visit(a, newTab = false)
    assertEquals(l1.tabs.map(_.path), List(a))
    val l2 = l1.visit(b, newTab = false)
    assertEquals(l2.tabs.map(_.path), List(b))
    val l3 = l2.visit(c, newTab = true)
    assertEquals(l3.tabs.map(_.path), List(b, c))
    assertEquals(l3.active.map(_.path), Some(c))
    // 通知から b のメッセージを開く: タブは増えず、b に移り、メッセージの位置を持つ
    val l4 = l3.visit(b + "?m=1", newTab = true)
    assertEquals(l4.tabs.map(_.path), List(b + "?m=1", c))
    assertEquals(l4.active.map(_.path), Some(b + "?m=1"))
  }

  test("一覧の画面から会話を開くと新しいタブ. 会話から一覧に移るのは置き換え") {
    val l = TabList().visit("/activity", newTab = false).visit(a, newTab = false)
    assertEquals(l.tabs.map(_.path), List("/activity", a))
    val l2 = l.visit("/saved", newTab = false)
    assertEquals(l2.tabs.map(_.path), List("/activity", "/saved"))
  }

  test("閉じると右（無ければ左）に移る. 並べ替え. 今のタブの場所の書き換え") {
    val l = TabList().visit(a, false).visit(b, true).visit(c, true)
    val ids = l.tabs.map(_.id)
    val closed = l.select(ids(1)).close(ids(1))
    assertEquals(closed.tabs.map(_.path), List(a, c))
    assertEquals(closed.current, ids(2))
    assertEquals(closed.close(ids(2)).current, ids(0))
    assertEquals(closed.close(ids(2)).close(ids(0)), TabList(Nil, 0))
    assertEquals(l.move(ids(2), Some(ids(0))).tabs.map(_.path), List(c, a, b))
    assertEquals(l.move(ids(0), None).tabs.map(_.path), List(b, c, a))
    assertEquals(l.touch(c + "/t/x").active.map(_.path), Some(c + "/t/x"))
    assertEquals(l.touch(a), l)
  }

  test("スレッドは、新しいタブで開くとチャンネルとは別のタブ（スレッドごと）. ふつうに移るとチャンネルのタブ") {
    val t1 = a + "/t/00000000-0000-0000-0000-000000000001"
    val t2 = a + "/t/00000000-0000-0000-0000-000000000002"
    val l = TabList().visit(a, false)
    // チャンネルの中でスレッドを開く（URL だけ変わる）: 同じタブ
    val inside = l.touch(t1)
    assertEquals(inside.tabs.map(_.path), List(t1))
    // 通知などからスレッドを開く: スレッドごとに別のタブ
    val l2 = inside.visit(t1 + "?m=9", newTab = true)
    assertEquals(
      l2.tabs.map(t => (t.path, t.root)),
      List(t1 -> None, (t1 + "?m=9") -> Some("00000000-0000-0000-0000-000000000001"))
    )
    val l3 = l2.visit(t2, newTab = true)
    assertEquals(l3.tabs.length, 3)
    // 同じスレッドをもう一度: そのスレッドのタブに移る
    val l4 = l3.visit(t1, newTab = true)
    assertEquals((l4.tabs.length, l4.active.flatMap(_.root)), (3, Some("00000000-0000-0000-0000-000000000001")))
    // スレッドのタブで、別のスレッドの URL に書き換えない
    assertEquals(l4.touch(t2), l4)
    // ふつうに同じチャンネルへ移る: チャンネルのタブに移る
    val l5 = l4.visit(a, newTab = false)
    assertEquals((l5.tabs.length, l5.active.map(_.root)), (3, Some(None)))
    // 一覧から開いたスレッドも別のタブ
    val l6 = TabList().visit("/threads", false).visit(t2, false)
    assertEquals(l6.tabs.map(_.root), List(None, Some("00000000-0000-0000-0000-000000000002")))
    // 読み込みでは、同じチャンネルでもスレッドのタブは残す
    assertEquals(l4.clean.tabs.length, 3)
  }

  test("読み込んだものを整える") {
    val bad = TabList(List(TabItem(1, a), TabItem(2, a + "/t/x"), TabItem(3, "//evil"), TabItem(4, b)), 9)
    assertEquals(bad.clean, TabList(List(TabItem(1, a), TabItem(4, b)), 1))
  }

  test("最大数を超えたら、最後に見たのが古いタブから閉じる. 今のタブは残す") {
    val l = TabList().visit(a, false).visit(b, true).visit(c, true)
    val ids = l.tabs.map(_.id)
    assertEquals(l.limited(3), l)
    assertEquals(l.limited(2).tabs.map(_.path), List(b, c))
    // a を見直してから足すと、次に古い b が閉じる
    val d = "/c/00000000-0000-0000-0000-00000000000d"
    assertEquals(l.select(ids(0)).visit(d, true).limited(3).tabs.map(_.path), List(a, d, c))
    // 並べ替えても、見た順は変わらない
    assertEquals(l.move(ids(0), None).limited(2).tabs.map(_.path), List(b, c))
    // 閉じて隣に移ったタブも、見たことになる
    assertEquals(l.select(ids(0)).close(ids(0)).limited(1).tabs.map(_.path), List(b))
    // 前の版で覚えたタブ（seen が無い）は、開いた順. 今のタブは一番古くても残す
    val old = TabList(List(TabItem(3, c), TabItem(1, a), TabItem(2, b)), 1)
    assertEquals(old.limited(2).tabs.map(_.path), List(c, a))
    assertEquals(old.limited(1).tabs.map(_.path), List(a))
  }
}
