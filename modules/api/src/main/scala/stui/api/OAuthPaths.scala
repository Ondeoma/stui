package stui.api

import org.http4s.Method

/**
 * OAuth の連携のトークン（兄弟のサービスに渡すもの）で呼べる API。同意の画面の説明と合わせる。
 * 連携サービスが使うのは、通知（DM・チャンネルへの投稿）・投稿先に選ぶチャンネルの一覧・リンクの概要・受信 Webhook の作成と削除だけ。
 * DM・非公開チャンネルの本文・検索・添付・MCP などは、chat スコープを許したクライアント（AI エージェントなど）だけが使える。
 */
object OAuthPaths {

  private val exact: Set[(Method, String)] = Set(
    Method.GET -> "/api/me",
    Method.GET -> "/api/channels",
    Method.POST -> "/api/apps/notify",
    Method.POST -> "/api/messages/lookup",
    Method.POST -> "/api/channels/lookup",
    Method.POST -> "/api/hooks/incoming"
  )

  private val incomingHook = "^/api/hooks/incoming/[0-9a-fA-F-]{36}$".r

  def allowed(method: Method, path: String): Boolean =
    exact.contains(method -> path) || (method == Method.DELETE && incomingHook.matches(path))
}
