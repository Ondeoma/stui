package stui.api

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import stui.core.*
import stui.db.*
import sbirds.mail.{Mail, Mailer}

import java.util.UUID
import scala.concurrent.duration.*

/**
 * 通知（画面内・メール・プッシュ）。メールは少し待ってから送り、その間に画面で読んだら送らない。
 * プッシュ通知は、本人が営業時間を使っていれば、営業時間外は送らずに溜め、営業時間に入ったら送る（hours）。
 * 通知をミュートしている人（StatusMode.Dnd）には、プッシュ通知もメールも送らない（画面の中の通知には残る）。
 * 「画面を見ている間は送らない」設定の人が画面を見ているときは送らない（画面の中で知らせるので）。
 */
final class NotifyService(activity: ActivityStore,
                          cfg: ApiConfig,
                          mailDelaySeconds: Int,
                          push: Option[sbirds.push.PushService] = None,
                          hours: Option[WorkHoursStore] = None) {

  /** 1人に通知する（ボット・無効なユーザーは呼び出し側で除く）。 */
  def send(kind: String,
           to: UUID,
           actor: Option[UUID],
           channelId: Option[UUID],
           messageId: Option[UUID],
           title: String,
           body: String,
           link: String,
           mail: Boolean = true): IO[Unit] =
    sbirds.observe.Telemetry.span("notify.send", "kind" -> kind)(for {
      nid <- activity.notify(to, kind, channelId, messageId, actor, title, body.take(500))
      // この端末で受け取る設定（PWA のプッシュ通知）にしていれば、ブラウザを閉じていても知らせる
      _ <- push.traverse_(p =>
        pushOrDefer(
          p,
          to,
          nid,
          sbirds.push.PushMessage(title, body.take(500), link, Some(s"${channelId.getOrElse("")}:$kind"))
        ).start.void
      )
      _ <- IO.whenA(mail) {
        val text = List(
          title,
          "",
          body.take(2000),
          "",
          s"${cfg.publicUrl}$link",
          "",
          "-- ",
          "stui（通知の設定は画面右上のメニュー →「個人設定」で変えられます）"
        ).mkString("\n")
        activity.enqueueMail(
          Some(to),
          None,
          Some(nid),
          s"[stui] $title",
          text,
          Some(s"$to:${channelId.getOrElse("")}:$kind"),
          mailDelaySeconds
        )
      }
    } yield ()).handleErrorWith(e => sbirds.observe.Log.report(ErrorCode.NotifyFailed, e.toString, e))

  /** 営業時間内なら送り、営業時間外なら溜める（営業時間を使っていなければ、いつでも送る）。 */
  private def pushOrDefer(p: sbirds.push.PushService, to: UUID, nid: UUID, m: sbirds.push.PushMessage): IO[Unit] =
    hours match {
      case None => p.send(to, m)
      case Some(h) =>
        (h.quietNow(to), h.get(to), IO.realTimeInstant).flatMapN { case (quiet, (w, tz), now) =>
          if (quiet) IO.unit
          else if (WorkTime.isOpen(w, WorkTime.zone(tz), now)) withBadge(h, to, m).flatMap(p.send(to, _))
          else h.defer(to, Some(nid), m.title, m.body, m.url, m.tag)
        }.handleErrorWith(e => sbirds.observe.Log.report(ErrorCode.NotifyFailed, e.toString, e))
    }

  /**
   * アプリのアイコンに出す数を添える（本人の数え方の設定で、画面の数と同じにする）. 読めなければ数のない印のまま.
   * 「ベル＋未読の印」でベルが 0 のときは、チャンネルの未読を数えないので、数のない印にする.
   */
  private[api] def withBadge(h: WorkHoursStore, to: UUID, m: sbirds.push.PushMessage): IO[sbirds.push.PushMessage] =
    (h.uiPrefs(to), activity.unread(to)).mapN { (p, u) =>
      val n = stui.shared.BadgeMode.count(p.badgeMode, u.unread, u.mentions)
      m.copy(badge = Option.when(!(n == 0 && p.badgeMode == stui.shared.BadgeMode.BellUnread))(n))
    }.handleError(_ => m)

  /**
   * 営業時間に入った人に、溜めたプッシュ通知を送る（1分ごとに呼ぶ）。画面で既読になった分は送らない。
   * 同じ印（チャンネルと種類）の通知は最新の1件にまとめ、「ほか n 件」を添える。7日より古いものは捨てる。
   */
  def flushDeferred(now: java.time.Instant): IO[Unit] =
    (push, hours).tupled.traverse_ { (p, h) =>
      for {
        _ <- h.purge(now.minus(java.time.Duration.ofDays(7)))
        users <- h.pendingUsers(500)
        _ <- users.traverse_(u =>
          // 通知をミュートしている間は、溜めたまま待つ
          (h.get(u), h.mutedNow(u)).flatMapN { case ((w, tz), muted) =>
            IO.whenA(!muted && WorkTime.isOpen(w, WorkTime.zone(tz), now))(
              h.take(u).flatMap(rows =>
                NotifyService.summarize(rows).traverse_(m => withBadge(h, u, m).flatMap(p.send(u, _)))
              )
            )
          }
        )
      } yield ()
    }

  def deferredLoop: IO[Nothing] =
    Periodic.run(30.seconds, 1.minute, ErrorCode.DeferredPushFailed)(IO.realTimeInstant.flatMap(flushDeferred))

  /** メールの送信ワーカー（30秒ごと）。既読になった通知・止めた種類のメールは送らない。 */
  def mailLoop(mailer: Option[Mailer]): IO[Nothing] =
    Periodic.run(20.seconds, 30.seconds, ErrorCode.MailWorkerFailed) {
      activity.processMail(50) { row =>
        mailer match {
          case None => IO.pure(OutboxResult.Skip("SMTP が設定されていません"))
          case Some(m) =>
            (row.userId, row.toAddress) match {
              case (Some(uid), _) =>
                row.notificationId.fold(IO.pure(false))(activity.notificationRead).flatMap {
                  case true => IO.pure(OutboxResult.Skip("画面で既読になりました"))
                  case false => activity.mailHold(uid, PresenceFeed.OnlineSeconds).flatMap {
                      case (true, _) => IO.pure(OutboxResult.Skip("通知をミュートしています"))
                      case (_, true) => IO.pure(OutboxResult.Skip("画面を開いている間はメールを送らない設定です"))
                      case _ => activity.mailTarget(uid, row.notificationId).flatMap {
                          case None => IO.pure(OutboxResult.Skip("宛先のユーザーが無効か、メールアドレスがありません"))
                          case Some((addr, name)) => sbirds.observe.Telemetry.span("mail.send")(m.send(Mail(
                              addr,
                              name,
                              row.subject,
                              row.body
                            ))).as(OutboxResult.Sent).flatTap(_ => sbirds.observe.Metrics.count("stui.mails.sent"))
                        }
                    }
                }
              case (None, Some(addr)) => m.send(Mail(addr, addr, row.subject, row.body)).as(OutboxResult.Sent)
              case _ => IO.pure(OutboxResult.Skip("宛先がありません"))
            }
        }
      }
    }
}

object NotifyService {

  /** 溜めたプッシュ通知を、印（tag）ごとに最新の1件にまとめる（古い順）。まとめた件数が多ければ本文に「ほか n 件」を添える。 */
  def summarize(rows: List[DeferredPush]): List[sbirds.push.PushMessage] =
    rows.groupBy(r => r.tag.getOrElse(r.id.toString)).values.toList.map { g =>
      val last = g.maxBy(_.createdAt)
      val more = if (g.size > 1) s"\n（ほか ${g.size - 1} 件）" else ""
      last.createdAt -> sbirds.push.PushMessage(last.title, last.body + more, last.url, last.tag)
    }.sortBy(_._1).map(_._2)
}
