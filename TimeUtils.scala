import java.time.{LocalDateTime, Duration}
import java.time.format.DateTimeFormatter
import scala.util.Try

sealed trait DeadlineCategory
case object Overdue extends DeadlineCategory
case object Critical extends DeadlineCategory
case object Warning extends DeadlineCategory
case object Today extends DeadlineCategory
case object Normal extends DeadlineCategory

case class DeadlineInfo(
                         category: DeadlineCategory,
                         minutesLeft: Long,
                         hoursLeft: Long,
                         daysLeft: Long
                       )

case class DeadlineStatus(
                           message: String,
                           urgencyClass: String,
                           hoursLeft: Long,
                           secondsLeft: Long
                         )

object TimeUtils {
  private val formatterWithSeconds = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")
  private val formatterWithoutSeconds = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm")

  def parseDateTime(input: String): Option[LocalDateTime] = {
    List(
      Try(LocalDateTime.parse(input, formatterWithSeconds)),
      Try(LocalDateTime.parse(input, formatterWithoutSeconds)),
      Try(LocalDateTime.parse(input.replace("T", " ") + ":00", formatterWithSeconds)),
      Try(LocalDateTime.parse(input.replace("T", " "), formatterWithoutSeconds))
    ).collectFirst { case scala.util.Success(dt) => dt }
  }

  private val classifyDeadline: Long => DeadlineInfo = secondsLeft => {
    val minutesLeft = secondsLeft / 60
    val hoursLeft = secondsLeft / 3600
    val daysLeft = hoursLeft / 24

    val category = List(
      (() => secondsLeft < 0, Overdue: DeadlineCategory),
      (() => secondsLeft >= 0 && minutesLeft < 60, Critical: DeadlineCategory),
      (() => secondsLeft >= 0 && hoursLeft >= 1 && hoursLeft < 3, Warning: DeadlineCategory),
      (() => secondsLeft >= 0 && hoursLeft >= 3 && hoursLeft < 24, Today: DeadlineCategory),
      (() => secondsLeft >= 0 && hoursLeft >= 24, Normal: DeadlineCategory)
    ).collectFirst { case (condition, category) if condition() => category }
      .getOrElse(Normal)

    DeadlineInfo(category, minutesLeft, hoursLeft, daysLeft)
  }

  private val messageRules: Map[DeadlineCategory, DeadlineInfo => String] = Map(
    Overdue -> { info =>
      List(
        (() => info.minutesLeft < 60, s"ПРОСРОЧЕНО! ${info.minutesLeft} мин. назад"),
        (() => info.hoursLeft < 24, s"ПРОСРОЧЕНО! ${info.hoursLeft} ч. назад"),
        (() => true, s"ПРОСРОЧЕНО! ${info.daysLeft} дн. назад")
      ).collectFirst { case (condition, message) if condition() => message }
        .getOrElse("ПРОСРОЧЕНО!")
    },
    Critical -> { info =>
      List(
        (() => info.minutesLeft <= 5, "Срочно! Меньше 5 минут"),
        (() => info.minutesLeft <= 15, "Срочно! Меньше 15 минут"),
        (() => true, s"Срочно! Осталось ${info.minutesLeft} мин.")
      ).collectFirst { case (condition, message) if condition() => message }
        .getOrElse("Срочно!")
    },
    Warning -> (info => s"Скоро дедлайн! ${info.hoursLeft} ч."),
    Today   -> (info => s"Сегодня! ${info.hoursLeft} ч."),
    Normal  -> (info => s"Есть время! ${info.daysLeft} дн.")
  )

  private val urgencyClassMap: Map[DeadlineCategory, String] = Map(
    Overdue  -> "overdue",
    Critical -> "critical",
    Warning  -> "warning",
    Today    -> "today",
    Normal   -> "normal"
  )

  def getDeadlineStatus(deadline: LocalDateTime, now: LocalDateTime): DeadlineStatus = {
    val duration = Duration.between(now, deadline)
    val secondsLeft = duration.getSeconds

    val info = classifyDeadline(secondsLeft)
    val message = messageRules(info.category)(info)
    val urgencyClass = urgencyClassMap(info.category)
    val hoursLeft = secondsLeft / 3600

    DeadlineStatus(message, urgencyClass, hoursLeft, secondsLeft)
  }

  def formatDateTime(dateTime: LocalDateTime): String =
    dateTime.format(formatterWithoutSeconds)
}