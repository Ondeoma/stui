package stui.api

import cats.effect.*
import io.circe.Json
import sbirds.auth.{IdpProfile, UserEventHandler}
import sbirds.db.IdpAvatar
import stui.db.UserStore

/**
 * IdP（sruru）で使えなくなった・戻った・値が変わった利用者の処理（知らせ `/auth/user-events` と 1 日 1 回の照らし合わせから呼ばれる）.
 * 止める: 印（idp_revoked_at）を付け、画面のセッションを消す. つないでいるイベントの流れ（StreamRoutes）は、60 秒ごとの確かめで切れる.
 * APIキー・兄弟のサービスに出した連携のトークンは消さず、使うたびに印を見て断る（IdP で戻せば、そのまま使える）.
 * 戻す: IdP で止めた印だけを外す（管理者が付けた disabled は変えない）.
 * 値が変わった: 名前・メールアドレス・アイコンの URL を、ログインを待たずに合わせる.
 * どれも何度呼ばれても同じ結果で、知らない sub は何もしない.
 */
final class IdpUserEvents(users: UserStore) extends UserEventHandler {

  def revoked(sub: String, reason: String): IO[Unit] = users.idpRevoke(sub, reason)

  def restored(sub: String): IO[Unit] = users.idpRestore(sub)

  override def updated(sub: String, claims: Json): IO[Unit] = {
    val p = IdpProfile.of(claims)
    // sruru の picture は画像を変えても同じ URL なので、版を付けてブラウザに控えられた前の画像を出さない
    val picture = p.picture.map(u => p.updatedAt.fold(u)(IdpAvatar.bust(u, _)))
    users.updateFromIdp(sub, p.name, p.email, p.emailVerified.contains(true), picture)
  }
}
