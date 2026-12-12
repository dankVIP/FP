import scala.io.Source    // для чтения файлов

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

  def load(path: String): appConfig =
    val source = Source.fromFile(path, "UTF-8")

    val jsonText =
      try source.mkString   // считывает файл в строку
      finally source.close()    // закрываем файл

    val json = ujson.read(jsonText)   // преобразует текст json в структурированный объект в памяти для scala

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