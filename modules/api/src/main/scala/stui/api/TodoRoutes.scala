package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import stui.core.*
import stui.shared.*

import java.util.UUID

/** Todo の API（チャンネルの Todo・個人の Todo・カレンダーへの追加・skea での起票）. */
final class TodoRoutes(svc: TodoService, val sessions: SessionAuth, val access: ChannelAccess) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "todos" => getTodos(req)
    case req @ POST -> Root / "api" / "todos" => postTodos(req)
    case req @ GET -> Root / "api" / "todos" / "links" => getTodoLinks(req)
    case req @ GET -> Root / "api" / "todos" / "skea" / "projects" => getSkeaProjects(req)
    case req @ GET -> Root / "api" / "todos" / UuidVar(id) => getTodo(req, id)
    case req @ PATCH -> Root / "api" / "todos" / UuidVar(id) => patchTodo(req, id)
    case req @ DELETE -> Root / "api" / "todos" / UuidVar(id) => deleteTodo(req, id)
    case req @ POST -> Root / "api" / "todos" / UuidVar(id) / "calendar" / p if TodoCalendar.all.contains(p) =>
      postTodoCalendar(req, id, p)
    case req @ DELETE -> Root / "api" / "todos" / UuidVar(id) / "calendar" / p if TodoCalendar.all.contains(p) =>
      deleteTodoCalendar(req, id, p)
    case req @ POST -> Root / "api" / "todos" / UuidVar(id) / "skea" => postTodoSkea(req, id)
  }

  /** ?channel= があればそのチャンネルの Todo、なければ自分の Todo. ?done=true で完了も. */
  private def getTodos(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      param(req, "channel") match {
        case Some(c) =>
          scala.util.Try(UUID.fromString(c)).toOption.fold(err(ErrorCode.TodoInvalid, "channel が正しくありません"))(id =>
            respond(svc.list(s, Some(id), param(req, "done").contains("true")))(Ok(_))
          )
        case None => respond(svc.list(s, None, param(req, "done").contains("true")))(Ok(_))
      }
    )

  private def postTodos(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => body[TodoReq](req)(r => respond(svc.create(s, r))(Created(_))))

  private def getTodoLinks(req: Request[IO]): IO[Response[IO]] = authed(req)(s => svc.linkStatus(s).flatMap(Ok(_)))

  private def getSkeaProjects(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => respond(svc.skeaProjects(s))(Ok(_)))

  private def getTodo(req: Request[IO], id: UUID): IO[Response[IO]] = authed(req)(s => respond(svc.get(s, id))(Ok(_)))

  private def patchTodo(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => body[TodoPatch](req)(p => respond(svc.update(s, id, p))(Ok(_))))

  private def deleteTodo(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => respond(svc.delete(s, id))(_ => NoContent()))

  private def postTodoCalendar(req: Request[IO], id: UUID, p: String): IO[Response[IO]] =
    authed(req)(s => respond(svc.addEvent(s, id, p))(Ok(_)))

  private def deleteTodoCalendar(req: Request[IO], id: UUID, p: String): IO[Response[IO]] =
    authed(req)(s => respond(svc.removeEvent(s, id, p))(Ok(_)))

  private def postTodoSkea(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => body[TodoSkeaReq](req)(r => respond(svc.fileSkea(s, id, r))(Ok(_))))
}
