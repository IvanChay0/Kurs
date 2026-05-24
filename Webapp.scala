import akka.actor.ActorSystem
import akka.http.scaladsl.Http
import akka.http.scaladsl.server.Directives._
import akka.http.scaladsl.server.Route
import akka.http.scaladsl.marshallers.sprayjson.SprayJsonSupport._
import spray.json._
import java.time.LocalDateTime
import scala.concurrent.{ExecutionContext, Future}
import scala.io.Source
import scala.util.{Success, Failure, Try}

trait JsonFormats extends DefaultJsonProtocol {
  implicit val deadlineStatusFormat: RootJsonFormat[DeadlineStatus] =
    jsonFormat4(DeadlineStatus.apply)
  implicit val taskViewFormat: RootJsonFormat[TaskView] =
    jsonFormat7(TaskView.apply)
  implicit val taskRequestFormat: RootJsonFormat[TaskRequest] =
    jsonFormat3(TaskRequest.apply)
}

case class TaskRequest(title: String, description: String, deadline: String)

class TaskController(taskService: FunctionalTaskService)(implicit ec: ExecutionContext)
  extends JsonFormats {

  def getAllTasks: Route = {
    onComplete(taskService.getAllTasks) {
      case Success(tasks) => complete(tasks)
      case Failure(ex)    => complete(500, s"Ошибка: ${ex.getMessage}")
    }
  }

  def createTask(request: TaskRequest): Route = {
    onComplete(taskService.addTask(
      request.title,
      request.description,
      request.deadline
    ).value) {
      case Success(Right(task)) => complete(task)
      case Success(Left(error)) => complete(400, error)
      case Failure(ex)          => complete(500, s"Ошибка: ${ex.getMessage}")
    }
  }

  def toggleTask(id: Int): Route = {
    onComplete(taskService.toggleTask(id)) {
      case Success(Some(task)) => complete(task)
      case Success(None)       => complete(404, "Задача не найдена")
      case Failure(ex)         => complete(500, s"Ошибка: ${ex.getMessage}")
    }
  }

  def toggleFavorite(id: Int): Route = {
    onComplete(taskService.toggleFavorite(id)) {
      case Success(Some(task)) => complete(task)
      case Success(None)       => complete(404, "Задача не найдена")
      case Failure(ex)         => complete(500, s"Ошибка: ${ex.getMessage}")
    }
  }

  def deleteTask(id: Int): Route = {
    onComplete(taskService.deleteTask(id)) {
      case Success(true)  => complete("OK")
      case Success(false) => complete(404, "Задача не найдена")
      case Failure(ex)    => complete(500, s"Ошибка: ${ex.getMessage}")
    }
  }

  def getCurrentTime: Route = {
    complete(JsObject("currentTime" -> JsString(TimeUtils.formatDateTime(LocalDateTime.now()))))
  }

  def getIndexPage: Route = {
    Try(Source.fromResource("static/index.html").mkString) match {
      case Success(html) => complete(
        akka.http.scaladsl.model.HttpEntity(
          akka.http.scaladsl.model.ContentTypes.`text/html(UTF-8)`,
          html
        )
      )
      case Failure(ex) => complete(500, s"Ошибка загрузки страницы: ${ex.getMessage}")
    }
  }
}

object Routes extends JsonFormats {

  def apply(controller: TaskController): Route = {
    concat(
      pathEndOrSingleSlash {
        get { controller.getIndexPage }
      },
      path("api" / "time") {
        get { controller.getCurrentTime }
      },
      path("api" / "tasks") {
        get { controller.getAllTasks }
      },
      path("api" / "tasks") {
        post {
          entity(as[TaskRequest]) { request =>
            controller.createTask(request)
          }
        }
      },
      path("api" / "tasks" / IntNumber / "toggle") { id =>
        post { controller.toggleTask(id) }
      },
      path("api" / "tasks" / IntNumber / "favorite") { id =>
        post { controller.toggleFavorite(id) }
      },
      path("api" / "tasks" / IntNumber) { id =>
        delete { controller.deleteTask(id) }
      }
    )
  }
}

object WebApp extends App with JsonFormats {

  implicit val system: ActorSystem = ActorSystem("task-system")
  implicit val ec: ExecutionContext = system.dispatcher

  val service = new FunctionalTaskService()
  val controller = new TaskController(service)
  val routes = Routes(controller)

  val host = "localhost"
  val startPort = 8080
  val maxPort = 8090

  def startServer(port: Int): Unit = {
    Http().newServerAt(host, port).bind(routes).onComplete {
      case Success(binding) =>
        println(s"Server running on http://$host:$port")

        scala.sys.addShutdownHook {
          binding.unbind().onComplete(_ => system.terminate())
        }

      case Failure(_) if port < maxPort =>
        println(s"Port $port busy, trying ${port + 1}")
        startServer(port + 1)

      case Failure(ex) =>
        println(s"Failed to start: ${ex.getMessage}")
        system.terminate()
    }
  }

  startServer(startPort)
}