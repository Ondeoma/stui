package stui.api

import sbirds.links.{GoogleLink, LinkClient, LinkFailure}
import sbirds.shared.AppError
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.Accept
import stui.core.*
import stui.db.*
import stui.shared.*

import java.time.temporal.ChronoUnit
import java.util.UUID

/**
 * Todo から連携先を呼ぶ所: 期日の予定を自分のカレンダー（skuaka・Google カレンダー）に作る・直す・消す、skea で起票する.
 * どれも本人が OAuth で許可したトークンで、本人の権限で呼ぶ.
 */
final class TodoLinks(links: Map[String, LinkClient],
                      google: Option[GoogleLink],
                      publicUrl: String,
                      googleApi: String = "https://www.googleapis.com/calendar/v3") {

  private def skuaka = links.get(TodoCalendar.Skuaka)
  private def skea = links.get("skea")

  /** 連携先が設定されているか（None）・自分が連携済みか. */
  def status(uid: UUID): IO[TodoLinksDto] =
    (skuaka.traverse(_.connected(uid)), google.traverse(_.connected(uid)), skea.traverse(_.connected(uid)))
      .mapN(TodoLinksDto(_, _, _, skea.map(_.cfg.url)))

  /** Todo を開く URL（予定の説明・起票した本文に入れる）. */
  def todoUrl(t: TodoRow): String = publicUrl.stripSuffix("/") + Paths.todo(t.id)

  private def details(t: TodoRow): String =
    List(Option(t.note.trim).filter(_.nonEmpty), Some(s"stui の Todo: ${todoUrl(t)}")).flatten.mkString("\n\n")

  // ---------------------------------------------------------------- カレンダー

  /** 期日の予定を作る（作った予定の ID と、開く URL）. */
  def addEvent(uid: UUID, provider: String, t: TodoRow, tz: String): Res[(String, Option[String])] =
    t.dueDate match {
      case None => IO.pure(Left(AppError(ErrorCode.TodoDueRequired)))
      case Some(_) =>
        provider match {
          case TodoCalendar.Skuaka => skuaka.fold(notConfigured(provider))(addSkuaka(_, uid, t, tz))
          case TodoCalendar.Google => google.fold(notConfigured(provider))(addGoogle(_, uid, t, tz))
          case _ => notConfigured(provider)
        }
    }

  /** 期日・題名が変わったら予定も直す（届かなくても Todo の変更は止めない. 期日を外したら予定は消す）. */
  def syncEvent(e: TodoEventRow, t: TodoRow, tz: String): IO[Unit] =
    if t.dueDate.isEmpty then deleteEvent(e)
    else
      (e.provider match {
        case TodoCalendar.Skuaka => skuaka.traverse_(l => updateSkuaka(l, e, t, tz))
        case TodoCalendar.Google => google.traverse_(g =>
            g.call(
              e.userId,
              googleReq(Method.PATCH, s"/calendars/primary/events/${enc(e.eventId)}", Some(googleBody(t, tz)))
            )(_ => IO.unit).void
          )
        case _ => IO.unit
      }).handleErrorWith(x => sbirds.observe.Log.report(ErrorCode.TodoLinkFailed, s"予定を直せませんでした: ${e.provider}", x))

  /** 予定を消す（届かなくてもよい）. */
  def deleteEvent(e: TodoEventRow): IO[Unit] =
    (e.provider match {
      case TodoCalendar.Skuaka =>
        skuaka.traverse_(l =>
          l.call(e.userId, Request[IO](Method.DELETE, l.api(s"/api/events/${enc(e.eventId)}?scope=all")))(_ =>
            IO.unit
          ).void
        )
      case TodoCalendar.Google =>
        google.traverse_(g =>
          g.call(e.userId, googleReq(Method.DELETE, s"/calendars/primary/events/${enc(e.eventId)}", None))(_ =>
            IO.unit
          ).void
        )
      case _ => IO.unit
    }).handleError(_ => ())

  private def addSkuaka(l: LinkClient, uid: UUID, t: TodoRow, tz: String): Res[(String, Option[String])] =
    l.call(
      uid,
      Request[IO](Method.GET, l.api("/api/calendars")).putHeaders(Accept(MediaType.application.json))
    )(_.as[Json])
      .flatMap {
        case Left(f) => IO.pure(Left(failure(TodoCalendar.Skuaka, f)))
        case Right(cals) =>
          // 自分のメインのカレンダー（なければ自分が持ち主のもの）
          val mine = cals.asArray.toList.flatten.filter(c => c.hcursor.get[String]("role").toOption.contains("owner"))
          mine.sortBy(c => !c.hcursor.get[Boolean]("primary").getOrElse(false)).headOption
            .flatMap(_.hcursor.get[UUID]("id").toOption) match {
            case None => IO.pure(Left(AppError(ErrorCode.TodoLinkFailed, "skuaka に自分のカレンダーがありません")))
            case Some(cal) =>
              val req = Request[IO](Method.POST, l.api("/api/events")).withEntity(skuakaBody(cal, t, tz, None))
              l.call(uid, req)(_.as[Json]).map(
                _.leftMap(failure(TodoCalendar.Skuaka, _)).flatMap(j =>
                  j.hcursor.get[String]("id").leftMap(_ => AppError(ErrorCode.TodoLinkFailed, "skuaka の応答を読めませんでした"))
                    .map(_ -> Some(l.cfg.url))
                )
              )
          }
      }

  /** skuaka の予定は version を付けて置き換える（今の予定を読んでから）. */
  private def updateSkuaka(l: LinkClient, e: TodoEventRow, t: TodoRow, tz: String): IO[Unit] =
    l.call(e.userId, Request[IO](Method.GET, l.api(s"/api/events/${enc(e.eventId)}")))(_.as[Json]).flatMap {
      case Right(cur) =>
        (cur.hcursor.get[UUID]("calendarId").toOption, cur.hcursor.get[Int]("version").toOption).tupled.traverse_ {
          (cal, v) =>
            l.call(
              e.userId,
              Request[IO](
                Method.PUT,
                l.api(s"/api/events/${enc(e.eventId)}?scope=all")
              ).withEntity(skuakaBody(cal, t, tz, Some(v)))
            )(_ => IO.unit).void
        }
      case Left(_) => IO.unit
    }

  private def skuakaBody(cal: UUID, t: TodoRow, tz: String, version: Option[Int]): Json = {
    val (allDay, start, end) = span(t, tz)
    Json.obj(
      "calendarId" -> cal.asJson,
      "title" -> t.title.asJson,
      "description" -> details(t).asJson,
      "location" -> "".asJson,
      "allDay" -> allDay.asJson,
      "start" -> start.asJson,
      "end" -> end.asJson,
      "timezone" -> tz.asJson,
      "color" -> Json.Null,
      "recurrence" -> Json.Null,
      "attendees" -> Json.arr(),
      "reminders" -> Json.arr(),
      "version" -> version.asJson
    )
  }

  /** 終日なら (true, 期日, 期日)、時刻があれば (false, 始まり, 30 分後)（UTC の ISO 8601）. */
  private def span(t: TodoRow, tz: String): (Boolean, String, String) =
    (t.dueDate, t.dueTime) match {
      case (Some(d), Some(time)) =>
        val s = TodoTime.dueStart(d, Some(time), Op.zone(tz))
        (false, s.toString, s.plus(30, ChronoUnit.MINUTES).toString)
      case (Some(d), None) => (true, d.toString, d.toString)
      case _ => (true, "", "")
    }

  private def addGoogle(g: GoogleLink, uid: UUID, t: TodoRow, tz: String): Res[(String, Option[String])] =
    g.call(uid, googleReq(Method.POST, "/calendars/primary/events", Some(googleBody(t, tz))))(_.as[Json]).map(
      _.leftMap(failure(TodoCalendar.Google, _)).flatMap(j =>
        j.hcursor.get[String]("id").leftMap(_ => AppError(ErrorCode.TodoLinkFailed, "Google カレンダーの応答を読めませんでした"))
          .map(_ -> j.hcursor.get[String]("htmlLink").toOption.filter(_.startsWith("https://")))
      )
    )

  /** Google カレンダーの予定（終日の終わりの日は含まない次の日）. */
  private def googleBody(t: TodoRow, tz: String): Json = {
    def at(d: java.time.LocalDate) = Json.obj("date" -> d.toString.asJson)
    val (start, end) = (t.dueDate, t.dueTime) match {
      case (Some(d), Some(time)) =>
        val s = TodoTime.dueStart(d, Some(time), Op.zone(tz))
        def dt(i: java.time.Instant) = Json.obj("dateTime" -> i.toString.asJson, "timeZone" -> tz.asJson)
        (dt(s), dt(s.plus(30, ChronoUnit.MINUTES)))
      case (Some(d), None) => (at(d), at(d.plusDays(1)))
      case _ => (Json.obj(), Json.obj())
    }
    Json.obj("summary" -> t.title.asJson, "description" -> details(t).asJson, "start" -> start, "end" -> end)
  }

  private def googleReq(m: Method, path: String, body: Option[Json]): Request[IO] = {
    val r = Request[IO](m, Uri.unsafeFromString(googleApi + path)).putHeaders(Accept(MediaType.application.json))
    body.fold(r)(r.withEntity(_))
  }

  // ---------------------------------------------------------------- skea

  /** 起票先の候補（アーカイブしていないプロジェクト）. */
  def skeaProjects(uid: UUID): Res[List[SkeaProjectDto]] =
    skea.fold(notConfigured("skea")) { l =>
      l.call(
        uid,
        Request[IO](Method.GET, l.api("/api/projects")).putHeaders(Accept(MediaType.application.json))
      )(_.as[Json])
        .map(_.leftMap(failure("skea", _)).map(_.asArray.toList.flatten.flatMap { p =>
          val c = p.hcursor
          Option.when(!c.get[Boolean]("archived").getOrElse(false))(
            (
              c.get[UUID]("id").toOption,
              c.get[String]("key").toOption,
              c.get[String]("name").toOption
            ).mapN(SkeaProjectDto(_, _, _))
          ).flatten
        }))
    }

  /** skea で起票する（タスクのキーを返す）. 本文は Todo のメモと、元のメッセージ（なければ Todo）へのリンク. */
  def fileSkea(uid: UUID, t: TodoRow, projectId: UUID): Res[String] =
    skea.fold(notConfigured("skea")) { l =>
      val from =
        t.messageId.fold(s"[stui の Todo](${todoUrl(t)})")(m => s"[stui のメッセージ](${publicUrl.stripSuffix("/")}/m/$m)")
      val body = Json.obj(
        "title" -> t.title.asJson,
        "description" ->
          List(Option(t.note.trim).filter(_.nonEmpty), Some(s"$from から起票しました")).flatten.mkString("\n\n").asJson,
        "dueDate" -> t.dueDate.map(_.toString).asJson
      )
      l.call(uid, Request[IO](Method.POST, l.api(s"/api/projects/$projectId/tasks")).withEntity(body))(_.as[Json]).map(
        _.leftMap(failure("skea", _)).flatMap(j =>
          j.hcursor.get[String]("key").orElse(j.hcursor.downField("task").get[String]("key"))
            .leftMap(_ => AppError(ErrorCode.TodoLinkFailed, "skea の応答を読めませんでした"))
        )
      )
    }

  // ---------------------------------------------------------------- 失敗

  private def label(p: String): String = if p == "skea" then "skea" else TodoCalendar.label(p)

  private def notConfigured[A](p: String): Res[A] =
    IO.pure(Left(AppError(ErrorCode.TodoLinkNotConfigured, s"${label(p)} との連携は設定されていません")))

  /** 連携の失敗を利用者への文言にする（内部の URL・例外の文はログにだけ出す）. */
  private def failure(p: String, f: LinkFailure): AppError = f match {
    case LinkFailure.NotConnected =>
      AppError(ErrorCode.TodoLinkNotConnected, s"${label(p)} と連携していません。設定の画面で連携してください")
    case LinkFailure.Expired =>
      AppError(ErrorCode.TodoLinkExpired, s"${label(p)} との連携の期限が切れました。設定の画面で連携し直してください")
    case LinkFailure.Rejected(403) =>
      AppError(ErrorCode.TodoLinkForbidden, s"${label(p)} の連携に書き込みの許可がありません。設定の画面で連携し直してください")
    case LinkFailure.Rejected(code) => AppError(ErrorCode.TodoLinkFailed, s"${label(p)} が $code を返しました")
    case LinkFailure.Unreachable(e) =>
      AppError(ErrorCode.TodoLinkUnreachable, s"${label(p)} に接続できませんでした（${e.getClass.getSimpleName}）")
  }

  private def enc(id: String): String = java.net.URLEncoder.encode(id, "UTF-8")
}
