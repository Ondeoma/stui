package stui.api

import sbirds.db.*
import sbirds.shared.AppError

import cats.effect.*
import cats.syntax.all.*
import io.circe.{ACursor, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import org.http4s.*
import org.http4s.client.Client
import sbirds.links.Webhook
import stui.core.*
import stui.db.*
import stui.shared.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * Webhook。受信は Slack・Mattermost と同じ形の JSON（text・username・icon_url・attachments）でチャンネルに投稿する。
 * 送信はイベントを JSON で POST し（HMAC-SHA256 の署名付き）、応答に text があればボットとして返信する。
 * http は送信先（利用者が設定した URL）へ送るクライアント（Main で sbirds.net.NetGuard.client から作る。リダイレクトは追わない）。
 */
final class WebhookService(hooks: HookStore,
                           users: UserStore,
                           channels: ChannelStore,
                           chat: ChatService,
                           http: Client[IO],
                           cfg: ApiConfig) {

  def validUrl(u: String): Either[AppError, String] = {
    val t = u.trim
    if t.startsWith("https://") || (cfg.webhookAllowHttp && t.startsWith("http://")) then
      Uri.fromString(t).left.map(_ => AppError(ErrorCode.WebhookUrlInvalid)).map(_ => t)
    else
      Left(AppError(
        ErrorCode.WebhookUrlInvalid,
        if cfg.webhookAllowHttp then "URL は http(s):// で始めてください" else "URL は https:// で始めてください"
      ))
  }

  private def str(c: ACursor, k: String): Option[String] = c.get[String](k).toOption.map(_.trim).filter(_.nonEmpty)

  /** 受信の Webhook の投稿。 */
  def receive(h: IncomingRow, payload: Json): Res[MessageDto] = {
    val md = SlackPayload.toMarkdown(payload)
    if md.trim.isEmpty then IO.pure(Left(AppError(ErrorCode.WebhookTextRequired)))
    else
      channels.find(h.channelId).flatMap {
        case None => IO.pure(Left(AppError(ErrorCode.ChannelNotFound)))
        case Some(c) if c.archived => IO.pure(Left(AppError(ErrorCode.ChannelArchived, "チャンネルはアーカイブされています")))
        case Some(c) =>
          val c0 = payload.hcursor
          val name = str(c0, "username").orElse(h.username).getOrElse(h.name).filterNot(_.isControl).take(80)
          val icon = str(c0, "icon_url").orElse(h.iconUrl).filter(_.startsWith("https://"))
          // 送られてきたアイコン（画像・絵文字）が優先。なければ Webhook に選んだもの
          val sentIcon = str(c0, "icon_url").orElse(str(c0, "icon_emoji"))
          val emoji =
            str(c0, "icon_emoji").filter(_.length <= 40).map(HookIcons.normalize).orElse(if sentIcon.isEmpty &&
              h.iconUrl.isEmpty
            then h.iconEmoji
            else None)
          users.bot(s"bot:hook:${h.id}", h.name).flatMap(bot =>
            chat.publishBot(
              c,
              Author(bot, "webhook"),
              RichText.fromMarkdown(md),
              Json.obj(
                "username" -> name.asJson,
                "iconUrl" -> icon.asJson,
                "iconEmoji" -> emoji.asJson,
                "hook" -> h.id.asJson
              ).dropNullValues
            )
          )
      }
  }

  /** 送信の応答に text があれば返信する（response_type が comment ならスレッドに）。 */
  private def reply(d: DeliveryRow, body: String): IO[Unit] =
    parse(body).toOption.filter(_ => d.event == EventKind.MessageCreated).traverse_ { j =>
      val c = j.hcursor
      str(c, "text").traverse_ { text =>
        val channelId = d.payload.hcursor.downField("channel").get[UUID]("id").toOption
        val msg = d.payload.hcursor.downField("message")
        val thread = msg.get[Option[UUID]]("rootId").toOption.flatten
          .orElse(Option.when(str(c, "response_type").contains("comment"))(msg.get[UUID]("id").toOption).flatten)
        channelId.flatTraverse(channels.find).flatMap(_.traverse_ { ch =>
          hooks.outgoingRow(d.webhookId).flatMap(_.traverse_ { h =>
            users.bot(s"bot:outhook:${h.id}", h.name).flatMap(bot =>
              chat.publishBot(
                ch,
                Author(bot, "webhook"),
                RichText.fromMarkdown(text),
                Json.obj(
                  "username" -> str(c, "username").getOrElse(h.name).filterNot(_.isControl).take(80).asJson,
                  "iconUrl" -> str(c, "icon_url").filter(_.startsWith("https://")).asJson,
                  "hook" -> h.id.asJson
                ).dropNullValues,
                thread
              ).void
            )
          })
        })
      }
    }.handleErrorWith(e => sbirds.observe.Log.report(ErrorCode.WebhookReplyFailed, e.toString, e))

  /**
   * 送信先が許された宛先か。名前を引いた結果のすべての IP で確かめる（sbirds.net.NetGuard）。
   * 既定は外のアドレスだけ。WEBHOOK_ALLOW_PRIVATE でもループバック・リンクローカルは断る（ApiConfig.webhookPolicy）。
   */
  def publicHost(url: String): IO[Boolean] = sbirds.net.NetGuard.isAllowed(url, cfg.webhookPolicy)

  /** 送る中身。本文は payload.noSpaces そのもので、署名もこの本文で計算する（sbirds.links.Webhook）。 */
  def outgoing(d: DeliveryRow): Webhook.Send = Webhook.Send(d.url, d.event, d.id.toString, d.payload.noSpaces, d.secret)

  /** 結果の文言（中身・内部の様子がわかる文言は記録しない）。 */
  private val wording = Webhook.Wording(
    rejected = _ => "送信先が内部のネットワークのため送りませんでした",
    gone = "HTTP 410",
    failed = {
      case _: java.util.concurrent.TimeoutException => "時間切れ"
      case _ => "接続できませんでした"
    }
  )

  /**
   * 送る。宛先は送るたびに cfg.webhookPolicy で確かめる（http は確かめた IP にそのままつなぐので、確かめた後に名前の向き先が変わっても内部へ送らない）。
   * 応答に text があれば返信する。
   */
  def send(d: DeliveryRow): IO[(OutboxResult, Option[Int])] =
    // 署名の鍵を開けない（APP_SECRET を変えた・前の値を APP_SECRET_PREVIOUS に入れていない）なら送らない
    if d.secret.isEmpty then IO.pure((OutboxResult.Skip("署名の鍵を開けませんでした（署名の鍵を作り直してください）"), None))
    else
      sbirds.observe.Telemetry.span("webhook.deliver", "webhook.event" -> d.event)(
        Webhook.postReading(http, cfg.webhookPolicy, "Stui", outgoing(d), wording = wording).flatMap { r =>
          (if r.result == OutboxResult.Sent then reply(d, r.body) else IO.unit).as((r.result, r.status))
        }
      ).flatTap {
        (r, _) =>
          val result = r match {
            case OutboxResult.Sent => "sent"
            case _: OutboxResult.Retry => "retry"
            case _ => "skip"
          }
          sbirds.observe.Metrics.count("stui.webhook.deliveries", "result" -> result)
      }

  def loop: IO[Nothing] =
    Periodic.run(10.seconds, 5.seconds, ErrorCode.WebhookWorkerFailed)(hooks.processDeliveries(50)(send))

  def purgeLoop: IO[Nothing] =
    Periodic.run(1.hour, 24.hours, ErrorCode.WebhookPurgeFailed)(hooks.purgeDeliveries(30))
}
