import cats.data.EitherT
import cats.syntax.all._
import java.time.LocalDateTime
import scala.concurrent.{Future, ExecutionContext}

case class Task(
                 id: Int,
                 title: String,
                 description: String,
                 deadline: LocalDateTime,
                 completed: Boolean,
                 favorite: Boolean
               )

case class TaskView(
                     id: Int,
                     title: String,
                     description: String,
                     deadline: String,
                     deadlineStatus: DeadlineStatus,
                     completed: Boolean,
                     favorite: Boolean
                   )

case class TaskState(
                      tasks: List[Task],
                      nextId: Int
                    )

class FunctionalTaskService(implicit ec: ExecutionContext) {
  private var state: TaskState = TaskState(List.empty, 1)

  private val priorityMap = Map(
    "overdue"  -> 0,
    "critical" -> 1,
    "warning"  -> 2,
    "today"    -> 3,
    "normal"   -> 4
  )

  def getAllTasks: Future[List[TaskView]] = Future {
    val now = LocalDateTime.now()

    state.tasks
      .map(task => taskToView(task, now))
      .sortBy(sortCriteria)
  }

  private def sortCriteria(taskView: TaskView): (Int, Int, Long, Int) = {
    if (taskView.favorite) {
      (0, -1, Long.MinValue, taskView.id)
    } else if (taskView.completed) {
      (2, 999, Long.MaxValue, taskView.id)
    } else {
      val priority = priorityMap.getOrElse(taskView.deadlineStatus.urgencyClass, 5)
      val timeOrder = taskView.deadlineStatus.secondsLeft
      (1, priority, timeOrder, taskView.id)
    }
  }

  private def taskToView(task: Task, now: LocalDateTime): TaskView = {
    val status = TimeUtils.getDeadlineStatus(task.deadline, now)
    TaskView(
      task.id,
      task.title,
      task.description,
      TimeUtils.formatDateTime(task.deadline),
      status,
      task.completed,
      task.favorite
    )
  }

  def addTask(title: String, description: String, deadlineStr: String):
  EitherT[Future, String, TaskView] = {

    EitherT.fromOption[Future](
      TimeUtils.parseDateTime(deadlineStr),
      "Неверный формат даты. Используйте yyyy-MM-dd HH:mm"
    ).map { deadline =>
      val newTask = Task(state.nextId, title, description, deadline, false, false)
      state = state.copy(
        tasks = state.tasks :+ newTask,
        nextId = state.nextId + 1
      )
      taskToView(newTask, LocalDateTime.now())
    }
  }

  def toggleTask(id: Int): Future[Option[TaskView]] = Future {
    val now = LocalDateTime.now()

    state.tasks.find(_.id == id).map { task =>
      val updated = task.copy(completed = !task.completed)
      state = state.copy(
        tasks = state.tasks.map(t => if (t.id == id) updated else t)
      )
      taskToView(updated, now)
    }
  }

  def toggleFavorite(id: Int): Future[Option[TaskView]] = Future {
    val now = LocalDateTime.now()

    state.tasks.find(_.id == id).map { task =>
      val updated = task.copy(favorite = !task.favorite)
      state = state.copy(
        tasks = state.tasks.map(t => if (t.id == id) updated else t)
      )
      taskToView(updated, now)
    }
  }

  def deleteTask(id: Int): Future[Boolean] = Future {
    val exists = state.tasks.exists(_.id == id)
    state = state.copy(
      tasks = state.tasks.filterNot(_.id == id)
    )
    exists
  }
}