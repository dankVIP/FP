import scala.io.StdIn
import scala.util.Random

@main
def main(): Unit =
  // вывод информации об ошибке
  def passwordErrorMessage(error: passwordError): String =
    error match
      case passwordError.policyNotFound(name) =>
        s"Политика '$name' не найдена"

      case passwordError.invalidPolicy(name) =>
        s"Политика '$name' содержит ошибки"

      case passwordError.invalidLength(length, min, max) =>
        s"Недопустимая длина $length. Допустимая длина: от $min до $max"

      case passwordError.noEnabledGroups =>
        "Не включена ни одна группа символов"

      case passwordError.invalidGroupSettings =>
        "Некорректные настройки группы символов"

      case passwordError.insufficientLength(required, actual) =>
        s"Необходимо минимум $required символов, указано $actual"

      case passwordError.noAvailableCharacters =>
        "Нет доступных символов для генерации"

      case passwordError.insufficientUniqueCharacters =>
        "Недостаточно уникальных символов"

      case passwordError.invalidConsecutiveLimit =>
        "Некорректное ограничение одинаковых символов подряд"

      case passwordError.generationFailed =>
        "Не удалось сгенерировать пароль за 1000 попыток"

  // вывод ошибки пользователю
  def policyErrorMessage(name: String, error: policyError): String =
    val message = error match
      case policyError.invalidMinimumLength =>
        "minimumLength: минимальная длина должна быть не меньше 1"

      case policyError.invalidMaximumLength =>
        "maximumLength: максимальная длина меньше минимальной"

      case policyError.invalidDefaultLength(min, max) =>
        s"defaultLength: укажите длину от $min до $max"

      case policyError.noEnabledGroups =>
        "characterGroups: включите хотя бы одну группу символов"

      case policyError.negativeMinimumCount(groupName) =>
        s"$groupName.minimumCount: значение должно быть не меньше 0"

      case policyError.disabledRequiredGroup(groupName) =>
        s"Группа $groupName выключена, но содержит обязательные символы"

      case policyError.emptyGroup(groupName) =>
        s"Группа $groupName стала пустой после исключения запрещённых символов"

      case policyError.tooManyRequiredCharacters(required, maximum) =>
        s"Сумма обязательных символов ($required) превышает максимальную длину ($maximum)"

      case policyError.insufficientUniqueCharacters(available, required) =>
        s"Недостаточно уникальных символов: доступно $available, необходимо $required"

      case policyError.invalidConsecutiveLimit =>
        "maximumConsecutiveIdenticalCharacters: значение должно быть не меньше 1"

    s"Ошибка в политике '$name': $message"

  // преобразование ошибки в вывод пользователю
  def configErrorMessage(error: configError): String =
    error match
      case configError.fileNotFound(path) =>
        s"Файл конфигурации '$path' не найден."

      case configError.readFailed(path, reason) =>
        s"Не удалось прочитать '$path': $reason"

      case configError.invalidJson(reason) =>
        s"Неправильный формат JSON: $reason"

      case configError.invalidStructure(reason) =>
        s"Некорректная структура конфигурации: $reason"

      case configError.noPolicies =>
        "Конфигурация не содержит политик."

      case configError.missingDefaultPolicy(name) =>
        s"Политика по умолчанию '$name' не найдена."

      // преобразуем ошибки всех политик в общий список сообщений
      case configError.invalidPolicies(errors) =>
        errors.toList.flatMap {
          case (name, policyErrors) =>
            policyErrors.map(error =>
              policyErrorMessage(name, error)
            )
        }.mkString("\n")

  var invalidPolicies: Set[String] = Set.empty

  // обработка возможных ошибок при запуске
  var config = policyConfig.load("config.json") match
    case Right(loadedConfig) =>
      loadedConfig

    case Left(error) =>
      println(configErrorMessage(error))
      logger.write("password-generator.log", "ERROR", s"Ошибка загрузки конфигурации: ${error.productPrefix}"
      ) match
        // если успешно ничего не делаем
        case Right(_) =>
          ()
        // если ошибка извлекаем ее из Left
        case Left(logError.writeFailed(path, reason)) =>
          println(s"Не удалось записать журнал '$path': $reason")
      return

  // вызов записи и обработка результата
  def writeLog(level: String, message: String): Unit =
    logger.write(config.logFile, level, message) match
      case Right(_) =>
        ()
      case Left(logError.writeFailed(path, reason)) =>
        println(s"Не удалось записать журнал '$path': $reason")

  println(s"Политика по умолчанию: ${config.defaultPolicy}")
  println("===Генератор паролей===")
  println("Введите help для вывода доступных команд")

  // обработка генерации пароля
  def generateFor(policyName: String, requestedLength: Option[Int]): Unit =
    writeLog("INFO", "Запрос на генерацию пароля")
    val result = passwordService.generateFor(config, invalidPolicies, policyName, requestedLength)

    // выводим пароль или ошибку
    result match
      case Right((policy, password)) =>
        println(s"Политика: ${policy.name}")
        println(s"Длина: ${password.length}")
        println(s"Пароль: $password")
        writeLog("INFO", s"Выполнена генерация: policy=${policy.name}, length=${password.length}")

      case Left(error) =>
        println(passwordErrorMessage(error))
        writeLog("WARN", s"Генерация отклонена: ${error.productPrefix}")

  // вывод результата проверки пароля по политике
  def showCheckResult(policy: passwordPolicy, result: passwordCheckResult): Unit =
    println(s"Результат проверки по политике ${policy.name}:")
    def printCheck(description: String, passed: Boolean): Unit =
      val mark = if passed then "[+]" else "[-]"
      println(s"$mark $description")
    printCheck(s"Длина находится в пределах от ${policy.minimumLength} до ${policy.maximumLength}", result.lengthValid)

    result.groupChecks.foreach { group =>
      val groupTitle = group.groupName match
        case "lowercase" => "строчные буквы"
        case "uppercase" => "прописные буквы"
        case "digits" => "цифры"
        case "special" => "специальные символы"
        case _ => s"символы группы ${group.groupName}"

      printCheck(s"Содержит $groupTitle (не менее ${group.minimumCount})", group.passed)
    }

    printCheck("Содержит только разрешённые символы", result.allowedCharactersValid)

    printCheck("Не содержит запрещённых символов", result.forbiddenCharactersValid)

    printCheck("Не содержит запрещённых подстрок", result.forbiddenSubstringsValid)

    printCheck(s"Не содержит более ${policy.maximumConsecutiveIdenticalCharacters} одинаковых символов подряд", result.consecutiveValid)

    if policy.allowRepeatedCharacters then
      println("[+] Повторение символов разрешено политикой")
    else
      printCheck("Не содержит повторяющихся символов", result.repeatedValid)

    if policy.allowSpaces then
      println("[+] Пробелы разрешены политикой")
    else
      printCheck("Не содержит пробелов", result.spacesValid)

    if result.allPassed then
      println(s"Пароль соответствует политике ${policy.name}.")
    else
      println(s"Пароль не соответствует политике ${policy.name}.")

  // функция отображения выбранной политики
  def showPolicy(policy: passwordPolicy): Unit =
    println(s"Политика: ${policy.name}")
    println(s"Описание: ${policy.description}")
    println(s"Длина по умолчанию: ${policy.defaultLength}")
    println(s"Допустимая длина: от ${policy.minimumLength} до ${policy.maximumLength}")
    println("Разрешены:")

    val groupOrder = List("lowercase", "uppercase", "digits", "special")
    // проходим по каждой группе символов
    groupOrder.foreach { groupName =>
      policy.charactersGroups.get(groupName).foreach { group =>
        // показываем только разрешенные группы
        if group.enabled then
          val groupTitle = groupName match
            case "lowercase" => "строчные буквы"
            case "uppercase" => "прописные буквы"
            case "digits" => "цифры"
            case "special" => "специальные символы"
          if group.minimumCount > 0 then
            println(s"- $groupTitle, не менее ${group.minimumCount};")
          else
            println(s"- $groupTitle (необязательно);")
      }
    }
    // вывод запрещенных символов
    val forbidden =
      if policy.forbiddenCharacters.isEmpty then "нет"
      else policy.forbiddenCharacters.toList.mkString("")
    println(s"Запрещённые символы: $forbidden")

    val repeated =
      if policy.allowRepeatedCharacters then "разрешено"
      else "запрещено"
    println(s"Повторение символов: $repeated")

    println(s"Максимум одинаковых символов подряд: ${policy.maximumConsecutiveIdenticalCharacters}")

    val spaces =
      if policy.allowSpaces then "разрешены"
      else "запрещены"
    println(s"Пробелы: $spaces")

    val forbiddenSubstrings =
      if policy.forbiddenSubstrings.isEmpty then "нет"
      else policy.forbiddenSubstrings.mkString(", ")

    println(s"Запрещённые подстроки: $forbiddenSubstrings")

  // проверяем все политики при запуске
  val validationResults =
    policyValidator.validatePolicies(config)

  // записываем запуск приложения
  writeLog("INFO", "Приложение запущено")
  // записываем количество загруженных политик
  writeLog("INFO", s"Загружено политик: ${config.policies.size}")
  // записываем завершение проверки конфигурации
  writeLog("INFO", "Валидация конфигурации завершена")
  // получаем названия политик с ошибками
  invalidPolicies = validationResults.collect {
    case (name, errors) if errors.nonEmpty => name
  }.toSet
  // выводим найденные ошибки
  validationResults.foreach {
    case (name, errors) =>
      errors.foreach { error =>
        val message = policyErrorMessage(name, error)
        println(message)
        writeLog("ERROR", message)
      }
  }
  // проверяем наличие политики по умолчанию
  if !config.policies.contains(config.defaultPolicy) then
    val error = configError.missingDefaultPolicy(config.defaultPolicy)
    println(configErrorMessage(error))
    writeLog("ERROR", configErrorMessage(error))

  var running = true
  while running do
    print("> ")
    val input = Option(StdIn.readLine())
    input match
      case None =>
        running = false

      case Some(line) =>
        commandParser.parseCommand(line) match
          case Right(Command.help) =>
            println("Доступные команды:")
            commandParser.menu.foreach { item =>
              println(s"${item.name} - ${item.description}")
            }

          case Right(Command.policies) =>
            println("Доступные политики:")
            println("Название     Длина     Описание")
            config.policies.toSeq.sortBy(_._1).foreach {
              case (name, policy) =>
                val length = s"${policy.minimumLength}–${policy.maximumLength}"
                println(f"$name%-12s $length%-10s ${policy.description}%s")
            }

          case Right(Command.showPolicy(policyName)) =>
            config.policies.get(policyName) match
              case Some(policy) =>
                showPolicy(policy)
              case None =>
                println("Политика не найдена")
                writeLog("WARN", "Политика не найдена")

          case Right(Command.generate(policyName, length)) =>
            val name = policyName.getOrElse(config.defaultPolicy)
            generateFor(name, length)

          case Right(Command.check(policyName)) =>
            config.policies.get(policyName) match
              case Some(policy) =>
                writeLog("INFO", s"Запрос на проверку пароля: policy=$policyName")
                print("Введите пароль: ")

                Option(StdIn.readLine()) match
                  case Some(password) =>
                    val result = passwordService.checkPassword(policy, password)

                    showCheckResult(policy, result)

                    val status = if result.allPassed then "success" else "failed"

                    writeLog(
                      "INFO",
                      s"Выполнена проверка: policy=$policyName, result=$status"
                    )

                  case None =>
                    running = false

              case None =>
                println("Политика не найдена")
                writeLog("WARN", "Политика не найдена")

          case Right(Command.reload) =>
            writeLog("INFO", "Запрос на перезагрузку конфигурации")

            val result: Either[List[configError], appConfig] =
              policyConfig.load("config.json")
                .left.map(error => List(error))
                .flatMap(newConfig =>
                  policyValidator.validateConfig(newConfig)
                )

            result match
              case Right(newConfig) =>
                config = newConfig
                invalidPolicies = Set.empty

                println("Конфигурация успешно перезагружена")
                writeLog("INFO", "Конфигурация успешно перезагружена")

              case Left(errors) =>
                errors.foreach { error =>
                  val message = configErrorMessage(error)
                  println(message)

                  error match
                    case configError.invalidPolicies(_) =>
                      writeLog("ERROR", message.replaceAll("\\s+", " "))

                    case _ =>
                      writeLog("ERROR", error.productPrefix)
                }

                println("Продолжаем использовать предыдущую конфигурацию.")
                writeLog("ERROR", "Перезагрузка отклонена")

          case Right(Command.createPolicy) =>
            ()

          case Right(Command.exit) =>
            running = false

          case Left(error) =>
            error match
              case CommandError.emptyInput =>
                println("Введите команду")

              case CommandError.unknownCommand(name) =>
                println("Неизвестная команда")

              case CommandError.invalidArguments(name) =>
                println(s"Некорректные аргументы команды $name")

              case CommandError.missingPolicyName(name) =>
                println(s"Укажите название политики для команды $name")

              case CommandError.invalidLength(value) =>
                println(s"Ошибка: '$value' не является целым числом.")

            writeLog("WARN", "Ошибка разбора команды")

  writeLog("INFO", "Программа завершена")
  println("Программа завершена")