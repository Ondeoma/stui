package stui.api

import sbirds.db.*
import sbirds.shared.AppError
import cats.data.EitherT
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import stui.core.*
import stui.db.*
import stui.shared.*

import java.time.{Instant, LocalDate}
import java.util.UUID
import scala.concurrent.duration.*

/**
 * Todo（チャンネルの Todo と個人の Todo）. チャンネルの Todo は、見るのはチャンネルを見られる人、変えるのは投稿できる人.
 * 個人の Todo は作った人だけ. 期日の通知は担当者（いなければ作った人）に、stui のボットの DM と通知で送る.
 */
final class TodoService(store: TodoStore,
                        channels: ChannelStore,
                        access: ChannelAccess,
                        links: TodoLinks,
                        chat: ChatService,
                        notifier: NotifyService,
                        bot: IO[User]) {

  private type R[A] = EitherT[IO, AppError, A]
  private def lift[A](r: Res[A]): R[A] = EitherT(r)
  private def pure[A](a: A): R[A] = EitherT.rightT(a)
  private def fail[A](c: ErrorCode, detail: String = ""): R[A] =
    EitherT.leftT(if detail.isEmpty then AppError(c) else AppError(c, detail))

  // ---------------------------------------------------------------- 権限

  private def found(id: UUID): R[TodoRow] = EitherT.fromOptionF(store.row(id), AppError(ErrorCode.TodoNotFound))

  /** 見られる Todo（個人の Todo は作った人だけ. ほかの人には無いものとして 404）. */
  private def visible(s: AuthSession, id: UUID, need: Need): R[TodoRow] =
    found(id).flatMap(t =>
      t.channelId match {
        case None => if t.ownerId == s.user.id then pure(t) else fail(ErrorCode.TodoNotFound)
        case Some(c) =>
          lift(access.channel(s, c, need)).leftMap(e =>
            if e.status == 404 then AppError(ErrorCode.TodoNotFound) else e
          ).as(t)
      }
    )

  private def editable(s: AuthSession, id: UUID): R[TodoRow] =
    visible(s, id, Need.Post).flatMap(t => if s.canWrite then pure(t) else fail(ErrorCode.ApiKeyReadOnly))

  private def dto(s: AuthSession, id: UUID): R[TodoDto] =
    EitherT.fromOptionF(store.one(s.user.id, id), AppError(ErrorCode.TodoNotFound))

  // ---------------------------------------------------------------- 一覧・作る・変える・消す

  /** チャンネルの Todo（channelId があれば）か、自分の Todo（個人の Todo と、自分が担当のチャンネルの Todo）. */
  def list(s: AuthSession, channelId: Option[UUID], includeDone: Boolean): Res[List[TodoDto]] =
    pullGoogle(s.user.id) *>
      (channelId match {
        case Some(c) =>
          access.channel(s, c, Need.Read).flatMap(_.traverse(_ => store.forChannel(s.user.id, c, includeDone)))
        case None => store.mine(s.user.id, includeDone).map(Right(_))
      })

  def get(s: AuthSession, id: UUID): Res[TodoDto] = visible(s, id, Need.Read).flatMap(_ => dto(s, id)).value

  def create(s: AuthSession, r: TodoReq): Res[TodoDto] =
    (for {
      _ <- if s.canWrite then pure(()) else fail[Unit](ErrorCode.ApiKeyReadOnly)
      _ <- r.channelId.traverse_(c => lift(access.channel(s, c, Need.Post)))
      _ <- r.messageId.traverse_(m => lift(access.message(s, m, Need.Read)))
      title <- titleOf(r.title)
      note <- noteOf(r.note.getOrElse(""))
      assignee <- assigneeOf(r.channelId, r.assigneeId)
      (due, time) <- dueOf(r.dueDate, r.dueTime)
      specs <- specsOf(r.notices.getOrElse(if due.isDefined then List(TodoNotice.Default) else Nil))
      row =
        TodoRow(UUID.randomUUID(), r.channelId, s.user.id, title, note, r.messageId, assignee, due, time, None, None)
      ns <- EitherT.liftF(noticesAt(row, specs))
      _ <- EitherT.liftF(store.create(row, s.user.id, ns))
      _ <- EitherT.liftF(autoAdd(row))
      d <- dto(s, row.id)
    } yield d).value

  def update(s: AuthSession, id: UUID, p: TodoPatch): Res[TodoDto] =
    (for {
      cur <- editable(s, id)
      title <- p.title.fold(pure(cur.title))(titleOf)
      note <- p.note.fold(pure(cur.note))(noteOf)
      assignee <- p.assigneeId.fold(pure(cur.assigneeId))(a =>
        if a.isEmpty then pure(None)
        else
          scala.util.Try(UUID.fromString(a)).toOption.fold(fail[Option[UUID]](ErrorCode.TodoInvalid, "担当者が正しくありません"))(
            u => assigneeOf(cur.channelId, Some(u))
          )
      )
      (due, time) <- (p.dueDate, p.dueTime) match {
        case (None, None) => pure((cur.dueDate, cur.dueTime))
        case (d, t) =>
          dueOf(
            d.fold(cur.dueDate.map(_.toString))(Option(_).filter(_.nonEmpty)),
            t.fold(cur.dueTime)(Option(_).filter(_.nonEmpty))
          )
      }
      specs <- p.notices.traverse(specsOf)
      doneAt = p.done.fold(cur.doneAt)(d => if d then cur.doneAt.orElse(Some(java.time.Instant.now())) else None)
      next = cur.copy(title = title, note = note, assigneeId = assignee, dueDate = due, dueTime = time, doneAt = doneAt)
      timing = due != cur.dueDate || time != cur.dueTime || next.recipient != cur.recipient
      ns <- EitherT.liftF(
        if specs.isDefined || timing then
          specs.fold(store.notices(id))(IO.pure).flatMap(noticesAt(next, _)).map(Some(_))
        else IO.pure(None)
      )
      _ <- EitherT.liftF(store.update(next, s.user.id, p.done, ns))
      _ <- EitherT.liftF(
        if next.dueDate.isEmpty then
          // 期日を外したら予定も消す
          IO.whenA(cur.dueDate.isDefined)(removeEvents(store.events(id)))
        else
          // 担当が替わったら、前の担当のカレンダーに自動で入れた予定を消し、新しい担当のカレンダーに入れる
          IO.whenA(next.recipient != cur.recipient)(removeEvents(store.autoEvents(id, cur.recipient))) *>
            // 残った予定を直す（連携先に届かなくても Todo の変更は止めない. 待たない）
            // （Google ToDo リストのタスクは完了も合わせる）
            IO.whenA(timing || title != cur.title || note != cur.note || doneAt.isDefined != cur.doneAt.isDefined)(
              syncEvents(next).start.void
            ) *>
            IO.whenA(cur.dueDate.isEmpty || next.recipient != cur.recipient)(autoAdd(next))
      )
      d <- dto(s, id)
    } yield d).value

  def delete(s: AuthSession, id: UUID): Res[Unit] =
    (for {
      t <- editable(s, id)
      _ <- EitherT.liftF(removeEvents(store.events(id)))
      _ <- EitherT.liftF(store.delete(t, s.user.id))
    } yield ()).value

  // ---------------------------------------------------------------- 連携

  /** 期日の予定を自分のカレンダーに入れる（入れてあれば作り直さない）. */
  def addEvent(s: AuthSession, id: UUID, provider: String): Res[TodoDto] =
    (for {
      t <- visible(s, id, Need.Read)
      cur <- EitherT.liftF(store.event(id, s.user.id, provider))
      _ <- cur match {
        case Some(_) => pure(())
        case None =>
          for {
            tz <- EitherT.liftF(store.timezone(t.recipient))
            made <- lift(links.addEvent(s.user.id, provider, t, tz))
            _ <- EitherT.liftF(store.saveEvent(TodoEventRow(id, s.user.id, provider, made._1), made._2))
          } yield ()
      }
      d <- dto(s, id)
    } yield d).value

  /** 自分のカレンダーから予定を消す. */
  def removeEvent(s: AuthSession, id: UUID, provider: String): Res[TodoDto] =
    (for {
      _ <- visible(s, id, Need.Read)
      cur <- EitherT.liftF(store.event(id, s.user.id, provider))
      _ <- EitherT.liftF(cur.traverse_(e => links.deleteEvent(e) *> store.deleteEvent(id, s.user.id, provider)))
      d <- dto(s, id)
    } yield d).value

  def skeaProjects(s: AuthSession): Res[List[SkeaProjectDto]] = links.skeaProjects(s.user.id)

  /** skea で起票する（1 つの Todo は 1 回だけ）. */
  def fileSkea(s: AuthSession, id: UUID, r: TodoSkeaReq): Res[TodoDto] =
    (for {
      t <- editable(s, id)
      _ <- if t.skeaKey.isDefined then fail[Unit](ErrorCode.TodoAlreadyFiled) else pure(())
      key <- lift(links.fileSkea(s.user.id, t, r.projectId))
      _ <- EitherT.liftF(store.setSkeaKey(t, s.user.id, key))
      d <- dto(s, id)
    } yield d).value

  def linkStatus(s: AuthSession): IO[TodoLinksDto] = links.status(s.user.id)

  /** その人が今も見られる Todo か（チャンネルの Todo は、非公開チャンネルから外されると見られない）. */
  private def seenBy(t: TodoRow, user: UUID): IO[Boolean] =
    t.channelId.fold(IO.pure(true))(c => channels.access(c, user).map(_.exists((ch, m) => m.isDefined || ch.isPublic)))

  /**
   * 担当（いなければ作った人）が個人設定で「期日をカレンダーに入れる」にしていれば、連携しているカレンダーに予定を入れる
   * （入れてあるものは作り直さない. 届かなくても Todo の変更は止めない）.
   */
  private def autoAdd(t: TodoRow): IO[Unit] = {
    val to = t.recipient
    IO.whenA(t.dueDate.isDefined && t.doneAt.isEmpty)(
      (store.autoCalendar(to), seenBy(t, to)).mapN(_ && _).flatMap(on =>
        IO.whenA(on)(
          (links.status(to), store.timezone(to)).tupled.flatMap { (st, tz) =>
            val ps = List(TodoCalendar.Skuaka -> st.skuaka, TodoCalendar.Google -> st.google).collect {
              case (p, Some(true)) => p
            }
            ps.traverse_(p =>
              store.event(t.id, to, p).flatMap(cur =>
                IO.whenA(cur.isEmpty)(links.addEvent(to, p, t, tz).flatMap {
                  case Right((ev, url)) => store.saveEvent(TodoEventRow(t.id, to, p, ev), url, auto = true)
                  case Left(e) =>
                    sbirds.observe.Log.report(ErrorCode.TodoLinkFailed, s"予定を自動で入れられませんでした: $p ${e.message}")
                })
              )
            )
          }
        )
      )
    ).handleErrorWith(e => sbirds.observe.Log.report(ErrorCode.TodoLinkFailed, s"予定を自動で入れられませんでした: todo=${t.id}", e))
  }

  /** 予定を連携先から消し、覚えも消す（届かなくてもよい）. */
  private def removeEvents(es: IO[List[TodoEventRow]]): IO[Unit] =
    es.flatMap(_.parTraverse_(e => links.deleteEvent(e) *> store.deleteEvent(e.todoId, e.userId, e.provider)))

  /** その Todo の予定（入れた人ごと）を直す. 時刻は担当者のタイムゾーン. 見られなくなった人の予定は、直さずに消す. */
  private def syncEvents(t: TodoRow): IO[Unit] =
    (store.events(t.id), store.timezone(t.recipient)).flatMapN((es, tz) =>
      es.traverse_(e =>
        seenBy(t, e.userId).ifM(links.syncEvent(e, t, tz).void, removeEvents(IO.pure(List(e))))
      )
    ).handleErrorWith(e => sbirds.observe.Log.report(ErrorCode.TodoLinkFailed, s"予定を直せませんでした: todo=${t.id}", e))

  // ---------------------------------------------------------------- 入力の確かめ

  private def titleOf(s: String): R[String] = {
    val t = s.trim.replaceAll("\\s+", " ")
    if t.isEmpty then fail(ErrorCode.TodoTitleRequired)
    else if t.length > 300 then fail(ErrorCode.TodoInvalid, "内容は 300 文字までにしてください")
    else pure(t)
  }

  private def noteOf(s: String): R[String] =
    if s.length > 4000 then fail(ErrorCode.TodoInvalid, "メモは 4000 文字までにしてください") else pure(s.trim)

  /** 担当者はチャンネルの Todo だけ. チャンネルのメンバーから選ぶ. */
  private def assigneeOf(channelId: Option[UUID], a: Option[UUID]): R[Option[UUID]] =
    (channelId, a) match {
      case (Some(c), Some(u)) =>
        EitherT(channels.access(c, u).map(x =>
          if x.flatMap(_._2).isDefined then Right(Some(u)) else Left(AppError(ErrorCode.TodoAssigneeNotMember))
        ))
      case _ => pure(None)
    }

  private def dueOf(d: Option[String], t: Option[String]): R[(Option[LocalDate], Option[String])] =
    d.map(_.trim).filter(_.nonEmpty) match {
      case None =>
        if t.exists(_.trim.nonEmpty) then fail(ErrorCode.TodoInvalid, "時刻だけでなく期日も入れてください") else pure((None, None))
      case Some(ds) =>
        TodoTime.parseDate(ds) match {
          case None => fail(ErrorCode.TodoInvalid, "期日は yyyy-MM-dd で入れてください")
          case Some(day) =>
            t.map(_.trim).filter(_.nonEmpty) match {
              case None => pure((Some(day), None))
              case Some(ts) =>
                Recurrence.parseTime(ts).fold(fail(ErrorCode.TodoInvalid, "時刻は HH:mm で入れてください"))(lt =>
                  pure((Some(day), Some(f"${lt.getHour}%02d:${lt.getMinute}%02d")))
                )
            }
        }
    }

  private def specsOf(ns: List[String]): R[List[String]] = {
    val xs = ns.map(_.trim).filter(_.nonEmpty).distinct
    if xs.size > TodoNotice.Max then fail(ErrorCode.TodoInvalid, s"通知は ${TodoNotice.Max} つまでにしてください")
    else if !xs.forall(TodoTime.validNotice) then fail(ErrorCode.TodoInvalid, "通知の日時が正しくありません")
    else pure(xs)
  }

  /** 通知の日時（受け取る人のタイムゾーン. 過ぎていれば送ったことにする）. */
  private def noticesAt(t: TodoRow, specs: List[String]): IO[List[NoticeAt]] =
    store.timezone(t.recipient).map { tz =>
      val now = Instant.now()
      specs.map { sp =>
        val at = TodoTime.remindAt(sp, t.dueDate, Op.zone(tz))
        NoticeAt(sp, at, at.exists(!_.isAfter(now)))
      }
    }

  // ---------------------------------------------------------------- 期日の通知

  private def fire(n: TodoNoticeRow): IO[Unit] =
    store.row(n.todoId).flatMap(_.traverse_ { t =>
      val to = t.recipient
      for {
        // チャンネルの Todo は、受け取る人が今も見られるときだけ
        ok <- seenBy(t, to)
        ch <- t.channelId.flatTraverse(c => channels.access(c, to).map(_.map(_._1)))
        _ <- IO.whenA(ok) {
          for {
            b <- bot
            dm <- channels.openDm(List(to, b.id))
            due = t.dueDate.fold("")(d => s"${d.getMonthValue}月${d.getDayOfMonth}日" + t.dueTime.fold("")(" " + _))
            where = ch.filterNot(_.isDm).fold("")(c => s" · #${c.name}")
            md = s"📝 **Todo の期日**: ${t.title}（$due）\n\n[Todo を開く](${Paths.todo(t.id)})$where"
            res <- chat.publishBot(
              dm,
              Author(b, "todo"),
              RichText.fromMarkdown(md),
              Json.obj("todo" -> Json.obj("id" -> t.id.asJson))
            )
            _ <- res.toOption.traverse_(m =>
              notifier.send(
                NotificationKind.Reminder,
                to,
                None,
                Some(dm.id),
                Some(m.id),
                "Todo の期日",
                s"${t.title}（$due）",
                Paths.message(dm.id, Some(m.id), None)
              )
            )
          } yield ()
        }
      } yield ()
    })

  /** 時刻になった通知を送る（送った数）. */
  def fireDue: IO[Int] = store.processDueNotices(50)(fire)

  def noticeLoop: IO[Nothing] = Periodic.run(15.seconds, 20.seconds, ErrorCode.TodoNoticeWorkerFailed)(fireDue)

  // ---------------------------------------------------------------- Google ToDo リストの状態の取り込み

  /**
   * Google ToDo リストで完了にした・戻した・消したことを、5 分ごとに取り込む（1 ノードだけ）.
   * Tasks API には変わったことを知らせる仕組みが無いので読みに行く（変わったタスクだけ. 一覧を開いたときもその人の分を読む）.
   */
  def googleSyncLoop(lock: JobLock): IO[Nothing] =
    Periodic.run(1.minute, 5.minutes, ErrorCode.TodoGoogleSyncFailed)(
      lock.exclusive("todo-google-sync", 4.minutes)(syncGoogle)
    )

  /** 一覧を開いた人の Google ToDo リストを、その場で取り込む（同じ人は 30 秒に 1 回. 3 秒で諦めて、一覧は止めない）. */
  private val pulledAt = new java.util.concurrent.ConcurrentHashMap[UUID, java.lang.Long]()

  private def pullGoogle(uid: UUID): IO[Unit] =
    IO.whenA(links.googleEnabled)(IO.realTime.flatMap(now => IO(claim(uid, now.toMillis))).flatMap(ok =>
      IO.whenA(ok)(syncGoogleOf(uid).timeout(3.seconds).handleError(_ => ()))
    ))

  /** 前に取り込んでから 30 秒たっていれば、今を記して true. */
  private def claim(uid: UUID, now: Long): Boolean = {
    var ok = false
    pulledAt.compute(
      uid,
      (_, prev) =>
        if prev == null || now - prev >= 30000 then { ok = true; now }
        else prev
    )
    ok
  }

  /** Google ToDo リストにタスクを入れている人ごとに取り込む（一人の失敗でほかを止めない）. */
  def syncGoogle: IO[Unit] =
    IO.whenA(links.googleEnabled)(store.googleUsers.flatMap(_.traverse_(u =>
      syncGoogleOf(u).handleErrorWith(e =>
        sbirds.observe.Log.report(ErrorCode.TodoGoogleSyncFailed, s"Google ToDo リストを読めませんでした: user=$u", e)
      )
    )))

  /**
   * その人の Google ToDo リストで、前に読んだ時刻より後に変わったタスクを読み、完了・未完了を Todo に写す
   * （stui でそれより後に変えていれば写さない. 写したら、ほかの人が入れたタスクも合わせる）. 消したタスクは、覚えだけ消す.
   * 連携が切れた・許可が足りない人は、連携し直すまで飛ばす. 時計のずれと書き込みの遅れに備えて、1 分前から読む.
   */
  private def syncGoogleOf(uid: UUID): IO[Unit] =
    for {
      now <- IO.realTimeInstant
      since <- store.googleSince(uid)
      r <- links.googleChanges(uid, since.map(_.minusSeconds(60)))
      _ <- r.traverse_ { ts =>
        store.googleEvents(uid).flatMap { es =>
          val byTask = es.map(e => e.eventId -> e).toMap
          ts.flatMap(t => byTask.get(t.id).map(_ -> t)).traverse_ { (e, t) =>
            if t.deleted then store.deleteEvent(e.todoId, uid, TodoCalendar.Google)
            else
              store.row(e.todoId).flatMap(_.traverse_(row =>
                canEdit(uid, row).ifM(
                  store.setDoneFrom(row.id, t.completed, uid, t.updated).ifM(
                    store.row(row.id).flatMap(_.traverse_(syncEvents)),
                    IO.unit
                  ),
                  IO.unit
                )
              ))
          } *> store.googleSynced(uid, now)
        }
      }
    } yield ()

  /** 画面の外から完了にしてよいか（個人の Todo は作った人. チャンネルの Todo は、アーカイブしていないチャンネルのメンバー）. */
  private def canEdit(uid: UUID, t: TodoRow): IO[Boolean] =
    t.channelId match {
      case None => IO.pure(t.ownerId == uid)
      case Some(c) => channels.access(c, uid).map(_.exists((ch, m) => !ch.archived && m.isDefined))
    }
}
