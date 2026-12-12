import scala.io.StdIn
import cats.effect.{IO, IOApp}

object Main extends IOApp.Simple:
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

  // чтение пользовательского ввода через IO
  def readInput(prompt: String): IO[Option[String]] =
    IO.blocking {
      print(prompt)
      scala.Console.out.flush()
      Option(StdIn.readLine())
    }

  // запись в журнал по указанному пути
  def writeLogTo(path: String, level: String, message: String): IO[Unit] =
    logger.writeIO(path, level, message).flatMap {
      case Right(_) =>
        IO.unit

      case Left(logError.writeFailed(path, reason)) =>
        IO.println(s"Не удалось записать журнал '$path': $reason")
    }

  // запись в журнал текущей конфигурации
  def writeLog(config: appConfig, level: String, message: String): IO[Unit] =
    writeLogTo(config.logFile, level, message)

  // обработка генерации пароля
  def generateFor(config: appConfig, invalidPolicies: Set[String], policyName: String, requestedLength: Option[Int]): IO[Unit] =
    for
      _ <- writeLog(config, "INFO", "Запрос на генерацию пароля")
      result <- passwordService.generateForIO(config, invalidPolicies, policyName, requestedLength)
      _ <- result match
        case Right((policy, password)) =>
          for
            _ <- IO.println(s"Политика: ${policy.name}")
            _ <- IO.println(s"Длина: ${password.length}")
            _ <- IO.println(s"Пароль: $password")
            _ <- writeLog(config, "INFO", s"Выполнена генерация: policy=${policy.name}, length=${password.length}")
          yield ()

        case Left(error) =>
          for
            _ <- IO.println(passwordErrorMessage(error))
            _ <- writeLog(config, "WARN", s"Генерация отклонена: ${error.productPrefix}")
          yield ()
    yield ()

  // вывод результата проверки пароля по политике
  def showCheckResult(policy: passwordPolicy, result: passwordCheckResult): IO[Unit] =
    IO.blocking {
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
    }

  // функция отображения выбранной политики
  def showPolicy(policy: passwordPolicy): IO[Unit] =
    IO.blocking {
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
    }

  // последовательное выполнение IO для элементов списка
  def forEachIO[A](items: List[A])(f: A => IO[Unit]): IO[Unit] =
    items match
      case Nil =>
        IO.unit

      case head :: tail =>
        f(head).flatMap(_ => forEachIO(tail)(f))

  // вывод ошибок политик и запись в журнал
  def showValidationErrors(config: appConfig, results: Map[String, List[policyError]]): IO[Unit] =
    forEachIO(results.toList) {
      case (name, errors) =>
        forEachIO(errors) { error =>
          val message = policyErrorMessage(name, error)
          for
            _ <- IO.println(message)
            _ <- writeLog(config, "ERROR", message)
          yield ()
        }
    }

  // перезагрузка конфигурации
  def reload(config: appConfig, invalidPolicies: Set[String]): IO[(appConfig, Set[String])] =
    for
      _ <- writeLog(config, "INFO", "Запрос на перезагрузку конфигурации")
      loaded <- policyConfig.loadIO("config.json")
      result = loaded
        .left.map(error => List(error))
        .flatMap(newConfig =>
          policyValidator.validateConfig(newConfig)
        )
      nextState <- result match
        case Right(newConfig) =>
          for
            _ <- IO.println("Конфигурация успешно перезагружена.")
            _ <- writeLog(newConfig, "INFO", "Конфигурация успешно перезагружена")
          yield (newConfig, Set.empty[String])

        case Left(errors) =>
          for
            _ <- forEachIO(errors) { error =>
              val message = configErrorMessage(error)

              val logMessage = error match
                case configError.invalidPolicies(_) =>
                  message.replaceAll("\\s+", " ")

                case _ =>
                  error.productPrefix

              for
                _ <- IO.println(message)
                _ <- writeLog(config, "ERROR", logMessage)
              yield ()
            }

            _ <- IO.println("Продолжаем использовать предыдущую конфигурацию.")
            _ <- writeLog(config, "ERROR", "Перезагрузка отклонена")

          yield (config, invalidPolicies)
    yield nextState

  // завершение работы приложения
  def finish(config: appConfig): IO[Unit] =
    for
      _ <- writeLog(config, "INFO", "Приложение завершено")
      _ <- IO.println("Программа завершена")
    yield ()

  def commandErrorMessage(error: commandError): String =
    error match
      case commandError.emptyInput =>
        "Введите команду"

      case commandError.unknownCommand(name) =>
        "Неизвестная команда"

      case commandError.invalidArguments(name) =>
        s"Некорректные аргументы команды $name"

      case commandError.missingPolicyName(name) =>
        s"Укажите название политики для команды $name"

      case commandError.invalidLength(value) =>
        s"Ошибка: '$value' не является целым числом."


  // основной цикл обработки команд
  def loop(config: appConfig, invalidPolicies: Set[String]): IO[Unit] =

    // выполнение действия и переход к следующей команде
    def next(action: IO[Unit]): IO[Unit] =
      action.flatMap(_ => loop(config, invalidPolicies))

    readInput("> ").flatMap {
      case None =>
        finish(config)

      case Some(line) =>
        commandParser.parseCommand(line) match

          case Right(command.help) =>
            next(
              for
                _ <- IO.println("Доступные команды:")
                _ <- forEachIO(commandParser.menu) { item =>
                  IO.println(s"${item.name} - ${item.description}")
                }
              yield ()
            )

          case Right(command.policies) =>
            next(
              for
                _ <- IO.println("Доступные политики:")
                _ <- IO.println("Название     Длина     Описание")
                _ <- forEachIO(config.policies.toList.sortBy(_._1)) {
                  case (name, policy) =>
                    val length = s"${policy.minimumLength}–${policy.maximumLength}"
                    IO.println(f"$name%-12s $length%-10s ${policy.description}%s")
                }
              yield ()
            )

          case Right(command.showPolicy(policyName)) =>
            next(
              config.policies.get(policyName) match
                case Some(policy) =>
                  showPolicy(policy)

                case None =>
                  for
                    _ <- IO.println("Политика не найдена")
                    _ <- writeLog(config, "WARN", "Политика не найдена")
                  yield ()
            )

          case Right(command.generate(policyName, length)) =>
            val name = policyName.getOrElse(config.defaultPolicy)

            next(
              generateFor(config, invalidPolicies, name, length)
            )

          case Right(command.check(policyName)) =>
            config.policies.get(policyName) match
              case Some(policy) =>
                for
                  _ <- writeLog(config, "INFO", s"Запрос на проверку пароля: policy=$policyName")
                  input <- readInput("Введите пароль: ")

                  _ <- input match
                    case Some(password) =>
                      val result = passwordService.checkPassword(policy, password)
                      val status = if result.allPassed then "success" else "failed"

                      next(
                        for
                          _ <- showCheckResult(policy, result)
                          _ <- writeLog(config, "INFO", s"Выполнена проверка: policy=$policyName, result=$status")
                        yield ()
                      )

                    case None =>
                      finish(config)
                yield ()

              case None =>
                next(
                  for
                    _ <- IO.println("Политика не найдена")
                    _ <- writeLog(config, "WARN", "Политика не найдена")
                  yield ()
                )

          case Right(command.reload) =>
            reload(config, invalidPolicies).flatMap {
              case (newConfig, newInvalidPolicies) =>
                loop(newConfig, newInvalidPolicies)
            }

          case Right(command.createPolicy) =>
            next(IO.println("Команда пока не реализована."))

          case Right(command.exit) =>
            finish(config)

          case Left(error) =>
            next(
              for
                _ <- IO.println(commandErrorMessage(error))
                _ <- writeLog(config, "WARN", "Ошибка разбора команды")
              yield ()
            )
    }

  // точка входа приложения
  def run: IO[Unit] =
    policyConfig.loadIO("config.json").flatMap {

      case Right(config) =>
        val validationResults =
          policyValidator.validatePolicies(config)

        val invalidPolicies = validationResults.collect {
          case (name, errors) if errors.nonEmpty => name
        }.toSet

        for
          _ <- IO.println(s"Политика по умолчанию: ${config.defaultPolicy}")
          _ <- IO.println("===Генератор паролей===")
          _ <- IO.println("Введите help для вывода доступных команд")

          _ <- writeLog(config, "INFO", "Приложение запущено")
          _ <- writeLog(config, "INFO", s"Загружено политик: ${config.policies.size}")
          _ <- writeLog(config, "INFO", "Валидация конфигурации завершена")

          _ <- showValidationErrors(config, validationResults)

          _ <-
            if !config.policies.contains(config.defaultPolicy) then
              val error = configError.missingDefaultPolicy(config.defaultPolicy)

              for
                _ <- IO.println(configErrorMessage(error))
                _ <- writeLog(config, "ERROR", configErrorMessage(error))
              yield ()
            else
              IO.unit

          _ <- loop(config, invalidPolicies)
        yield ()

      case Left(error) =>
        for
          _ <- IO.println(configErrorMessage(error))
          _ <- writeLogTo(
            "password-generator.log",
            "ERROR",
            s"Ошибка загрузки конфигурации: ${error.productPrefix}"
          )
        yield ()
    }