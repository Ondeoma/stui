package stui.web

import stui.shared.OutgoingHookDto

/** 送信の Webhook の署名の鍵（作ったとき・作り直したときの応答でだけ受け取るので、画面には今だけ表示する）. */
object OutgoingSecret {

  /** 応答の一覧に入っている署名の鍵（なければ空）. */
  def of(hs: List[OutgoingHookDto]): String = hs.find(_.secret.nonEmpty).fold("")(_.secret)

  /** 確かめてから作り直し、新しい鍵を shown に渡す. */
  def regenerate(h: OutgoingHookDto)(shown: String => Unit): Unit =
    Dialog.confirm(s"「${h.name}」の署名の鍵を作り直しますか？（前の鍵では署名を確かめられなくなります）", "作り直す") {
      Toasts.report(Api.post[List[OutgoingHookDto]](s"/api/hooks/outgoing/${h.id}/secret"))(hs => shown(of(hs)))
    }
}
