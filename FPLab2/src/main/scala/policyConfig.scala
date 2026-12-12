// для чтения файлов
import java.nio.file.{Files, Paths, NoSuchFileException}
import scala.util.control.NonFatal
import cats.effect.IO

case class appConfig(
  defaultPolicy: String,
  logFile: String,
  policies: Map[String, passwordPolicy]
  )

object policyConfig:
  private def defaultCharacters(groupName: String): String =
    groupName match
      case "lowercase" => "abcdefghijklmnopqrstuvwxyz"
      case "uppercase" => "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
      case "digits" => "0123456789"
      case "special" => "!@#$%^&*_-+="
      case _ => ""

  // преобраз. json в объекты scala
  private def decode(json: ujson.Value): appConfig =
    val defaultPolicy = json("defaultPolicy").str
    val logFile = json("logFile").str

    // обращается к разделу политик в json, получение содержимого в виде map и преобраз. в объекты passwordPolicy
    val policies = json("policies").obj.toSeq.map {
      case (policyName, policyJson) =>

        // перебираем группы символов
        val groups = policyJson("characterGroups").obj.toSeq.map {
          case (groupName, groupJson) =>

            // проверяем указанны ли симвоы группы и используем их
            val characters = groupJson.obj
              .get("characters")
              .map(value => value.str)    // если найдены преобразуем в строку
              .getOrElse(defaultCharacters(groupName))

            // создаем объект группы
            groupName -> characterGroup(
              enabled = groupJson("enabled").bool,
              minimumCount = groupJson("minimumCount").num.toInt,
              characters = characters
            )
        }.toMap

        // создаем саму политику
        policyName -> passwordPolicy(
          name = policyName,
          description = policyJson("description").str,
          minimumLength = policyJson("minimumLength").num.toInt,
          maximumLength = policyJson("maximumLength").num.toInt,
          defaultLength = policyJson("defaultLength").num.toInt,
          charactersGroups = groups,
          forbiddenCharacters = policyJson("forbiddenCharacters").str,
          allowRepeatedCharacters = policyJson("allowRepeatedCharacters").bool,
          maximumConsecutiveIdenticalCharacters = policyJson("maximumConsecutiveIdenticalCharacters").num.toInt,
          allowSpaces = policyJson("allowSpaces").bool,
          forbiddenSubstrings = policyJson("forbiddenSubstrings").arr.map(_.str).toList
        )
    }.toMap   // преобразуем в map

    // собираем в объект и возвращ. из функции load
    appConfig(
      defaultPolicy = defaultPolicy,
      logFile = logFile,
      policies = policies
    )
  // ф. чтения файлов
  private def readFile(path: String): Either[configError, String] =
    try
      Right(Files.readString(Paths.get(path)))
      
    catch
      case _: NoSuchFileException =>
        Left(configError.fileNotFound(path))

      case NonFatal(error) =>
        Left(configError.readFailed(path, error.getMessage))

  // если json синтаксис нарушен -> исключение, преобраз. в Left
  private def parseJson(text: String): Either[configError, ujson.Value] =
    try
      Right(ujson.read(text))
    catch
      case NonFatal(error) =>
        Left(configError.invalidJson(error.getMessage))
  
  // преобраз. json в конф.
  private def decodeConfig(json: ujson.Value): Either[configError, appConfig] =
    try
      val config = decode(json)
      if config.policies.isEmpty then
        Left(configError.noPolicies)
      else
        Right(config)

    catch
      case NonFatal(error) =>
        Left(configError.invalidStructure(error.getMessage))

  // загрузка конфигурации через IO
  def loadIO(path: String): IO[Either[configError, appConfig]] = {
    // читает файл, разбирает json и преобраз. в объекст конфигурации
    IO.blocking(readFile(path))
      .map(result =>
        result
          .flatMap(text => parseJson(text))
          .flatMap(json => decodeConfig(json))
      )
  }