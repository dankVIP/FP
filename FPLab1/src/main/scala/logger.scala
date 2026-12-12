import java.nio.file.{Files, Paths, StandardOpenOption}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.util.control.NonFatal

object logger:
  // функция записи
  def write(path: String, level: String, message: String): Either[logError, Unit] =
    try
      // получение даты
      val timestamp = LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss"))
      // формирует строку с датой, событием и сообщением
      val logLine = s"$timestamp $level $message\n"
      // создает или добавляет в конец файла без удаления предыдущих
      Files.writeString(Paths.get(path), logLine, StandardOpenOption.CREATE, StandardOpenOption.APPEND)
      Right(())

    catch
      // нефатальная ошибка
      case NonFatal(error) =>
        Left(logError.writeFailed(path, Option(error.getMessage)
            .getOrElse(error.getClass.getSimpleName)
        ))