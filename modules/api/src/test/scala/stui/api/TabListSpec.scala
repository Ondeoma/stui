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
    assert(TabList.isThread(a + "/t/00000000-0000-0000-0000-000000000001"))
    assert(!TabList.isThread(a + "?m=1"))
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

  test("読み込んだものを整える. 数の上限") {
    val bad = TabList(List(TabItem(1, a), TabItem(2, a + "/t/x"), TabItem(3, "//evil"), TabItem(4, b)), 9)
    assertEquals(bad.clean, TabList(List(TabItem(1, a), TabItem(4, b)), 1))
    val many = (1 to TabList.Max + 5).foldLeft(TabList())((l, i) =>
      l.visit(f"/c/00000000-0000-0000-0000-$i%012d", true)
    )
    assertEquals(many.tabs.length, TabList.Max)
    assert(many.active.isDefined)
  }
}
