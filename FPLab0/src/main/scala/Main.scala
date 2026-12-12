import scala.io.StdIn
import scala.util.Random

@main
def main(): Unit =
  var invalidPolicies: Set[String] = Set.empty
  var config = policyConfig.load("config.json")

  // запись сообщения в журнал
  def writeLog(level: String, message: String): Unit =
    try
    // получаем текущую дату и время
      val timestamp =
        java.time.LocalDateTime.now().format(
          java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")
        )
      // формируем строку журнала
      val logLine = s"$timestamp $level $message\n"
        // добавляем запись в файл
      java.nio.file.Files.writeString(
        java.nio.file.Paths.get(config.logFile),
        logLine,
        java.nio.file.StandardOpenOption.CREATE,
        java.nio.file.StandardOpenOption.APPEND
      )
      catch
        case error: Exception =>
          println(s"Не удалось записать журнал: ${error.getMessage}")

  println(s"Политика по умолчанию: ${config.defaultPolicy}")
  println("===Генератор паролей===")
  println("Введите help для вывода доступных команд")

  // функция генерации пароля
  def generatePassword(policy: passwordPolicy, length: Int): Option[String] =
    val random = new Random()
    // получаем разрешенные группы и исключаем запрещённые символы
    val availableGroups = policy.charactersGroups.toSeq.collect {
      case (groupName, group) if group.enabled =>
        // удаляем не разрешенные символы из группы filterNot
        val characters = group.characters.filterNot { character =>
          policy.forbiddenCharacters.contains(character) || (!policy.allowSpaces && character.isWhitespace)
        }
        (groupName, group.minimumCount, characters)
    }
    // считаем обязательное количество символов
    val requiredCount = availableGroups.map(_._2).sum
    // Получаем общий набор разрешённых символов
    val allCharacters = availableGroups.flatMap(_._3).mkString
    // Проверяем соответствие пароля политике
    def isValid(password: String): Boolean =
      val groupsValid = availableGroups.forall {
        case (_, minimumCount, characters) =>
          password.count(character => characters.contains(character)) >= minimumCount
      }
      val forbiddenValid =
        password.forall(character => !policy.forbiddenCharacters.contains(character))
      val spacesValid =
        policy.allowSpaces || !password.exists(_.isWhitespace)
      val repeatedValid =
        policy.allowRepeatedCharacters || password.toSet.size == password.length
      val consecutiveValid =
        var previous: Option[Char] = None
        var count = 0
        password.forall { character =>
          if previous.contains(character) then
            count += 1
          else
            count = 1
          previous = Some(character)
          count <= policy.maximumConsecutiveIdenticalCharacters
        }

      val substringsValid =
        !policy.forbiddenSubstrings.exists { substring =>
          substring.nonEmpty && password.contains(substring)
        }

      password.length == length &&
        password.forall(character => allCharacters.contains(character)) &&
        groupsValid &&
        forbiddenValid &&
        spacesValid &&
        repeatedValid &&
        consecutiveValid &&
        substringsValid
    // проверяем, возможно ли создать пароль
    val invalidGroups = availableGroups.exists {
      case (_, minimumCount, characters) => minimumCount < 0 || (minimumCount > 0 && characters.isEmpty)
    }
    val canGenerate =
      length >= policy.minimumLength &&
        length <= policy.maximumLength &&
        availableGroups.nonEmpty &&
        !invalidGroups &&
        requiredCount <= length &&
        allCharacters.nonEmpty &&
        policy.maximumConsecutiveIdenticalCharacters >= 1 &&
        (policy.allowRepeatedCharacters || length <= allCharacters.length)
    if !canGenerate then
      None
    else
      var result: Option[String] = None
      var attempts = 0
      // пытаемся получить подходящий пароль если больше 1000 попыток - пароль не найден
      while attempts < 1000 && result.isEmpty do
        // добавляем обязательные символы каждой группы
        val requiredCharacters = availableGroups.flatMap {
          case (_, minimumCount, characters) =>
            Vector.fill(minimumCount) {
              characters(random.nextInt(characters.length))
            }
        }
        // заполняем оставшуюся длину случайными символами
        val remainingCount = length - requiredCharacters.length
        val remainingCharacters = Vector.fill(remainingCount) {
          allCharacters(random.nextInt(allCharacters.length))
        }
        // перемешиваем символы
        val candidate = random.shuffle(requiredCharacters ++ remainingCharacters).mkString
        // сохраняем подходящий пароль
        if isValid(candidate) then
          result = Some(candidate)
        attempts += 1
      result
  // обработка генерации пароля
  def generateFor(policyName: String, requestedLength: Option[Int]): Unit =
    writeLog("INFO", s"Запрос на генерацию пароля: policy=$policyName")
    config.policies.get(policyName) match
      case None =>
        println("Политика не найдена.")
        writeLog("WARN", s"Политика не найдена: $policyName")
      case Some(policy) if invalidPolicies.contains(policyName) =>
        println(s"Нельзя сгенерировать пароль: политика '$policyName' содержит ошибки.")
        println("Исправьте настройки в config.json и перезапустите программу.")
      case Some(policy) =>
        val length = requestedLength.getOrElse(policy.defaultLength)
        if length < policy.minimumLength || length > policy.maximumLength then
          println(s"Ошибка: длина $length не разрешена политикой '${policy.name}'.")
        else
          generatePassword(policy, length) match
            case Some(password) =>
              println(s"Политика: ${policy.name}")
              println(s"Длина: $length")
              println(s"Пароль: $password")
              writeLog("INFO", s"Выполнена генерация: policy=${policy.name}, length=$length")
            case None =>
              println(s"Не удалось сгенерировать пароль по политике '${policy.name}'.")
              println("Проверьте ограничения и наборы символов.")
              writeLog("ERROR", s"Не удалось выполнить генерацию: policy=${policy.name}")

  def generateWithLength(policyName: String, lengthText: String): Unit =
    lengthText.toIntOption match
      case Some(length) =>
        generateFor(policyName, Some(length))

      case None =>
        println(s"Ошибка: '$lengthText' не является целым числом.")

  def checkPassword(policy: passwordPolicy, password: String): Boolean =
    println(s"Результат проверки по политике ${policy.name}:")
    // проверка длины пароля
    val lengthValid =
      password.length >= policy.minimumLength && password.length <= policy.maximumLength
    // проверяем минимальное количество символов каждой группы
    val groupChecks = policy.charactersGroups.toSeq.collect {   // collect чтобы одновременной преобразовывать и отбирать элементы
      case (groupName, group) if group.enabled && group.minimumCount > 0 =>
        // считаем сколько символов пароля => группе
        val count = password.count(character =>
          group.characters.contains(character)
        )
        val groupTitle = groupName match
          case "lowercase" => "строчные буквы"
          case "uppercase" => "прописные буквы"
          case "digits" => "цифры"
          case "special" => "специальные символы"
          case _ => s"символы группы $groupName"

        (s"Содержит $groupTitle (не менее ${group.minimumCount})",
          count >= group.minimumCount)
    }
    // получаем все разрешённые символы
    val allowedCharacters = policy.charactersGroups.values
      .filter(_.enabled)
      .flatMap(_.characters)
      .toSet
    // проверяем нет символов из выключенных групп
    val allowedCharactersValid = password.forall { character =>
      allowedCharacters.contains(character) || (policy.allowSpaces && character.isWhitespace)
    }
    // проверяем запрещённые символы
    val forbiddenCharactersValid =
      password.forall(character =>
        !policy.forbiddenCharacters.contains(character)
      )
    // проверяем запрещённые подстроки
    val forbiddenSubstringsValid =
      !policy.forbiddenSubstrings.exists { substring =>
        substring.nonEmpty && password.contains(substring)
      }
    // проверяем повторение символов
    val repeatedValid =
      policy.allowRepeatedCharacters || password.toSet.size == password.length
    // проверяем пробелы
    val spacesValid = policy.allowSpaces || !password.exists(_.isWhitespace)
    // проверяем одинаковые символы подряд
    var previous: Option[Char] = None   //пред. символ
    var consecutiveCount = 0    // кол-во одинак. подряд
    val consecutiveValid = password.forall { character =>
      if previous.contains(character) then
        consecutiveCount += 1
      else
        consecutiveCount = 1
      previous = Some(character)
      consecutiveCount <= policy.maximumConsecutiveIdenticalCharacters
    }

    // функция вывода результата проверки
    def printCheck(description: String, passed: Boolean): Unit =
      val mark = if passed then "[+]" else "[-]"
      println(s"$mark $description")
    printCheck(s"Длина находится в пределах от ${policy.minimumLength} до ${policy.maximumLength}", lengthValid)
    // проверяем каждую группу символов
    groupChecks.foreach { case (description, passed) =>
      printCheck(description, passed)
    }
    printCheck("Содержит только разрешённые символы", allowedCharactersValid)
    printCheck("Не содержит запрещённых символов", forbiddenCharactersValid)
    printCheck("Не содержит запрещённых подстрок", forbiddenSubstringsValid)
    printCheck(s"Не содержит более ${policy.maximumConsecutiveIdenticalCharacters} одинаковых символов подряд", consecutiveValid)
    // проверяем повторения
    if policy.allowRepeatedCharacters then
      println("[+] Повторение символов разрешено политикой")
    else
      printCheck("Не содержит повторяющихся символов", repeatedValid)
    // проверяем пробелы
    if policy.allowSpaces then
      println("[+] Пробелы разрешены политикой")
    else
      printCheck("Не содержит пробелов", spacesValid)
    // определяем общий результат
    val allPassed = lengthValid &&
        groupChecks.forall(_._2) &&
        allowedCharactersValid &&
        forbiddenCharactersValid &&
        forbiddenSubstringsValid &&
        consecutiveValid &&
        repeatedValid &&
        spacesValid
    if allPassed then
      println(s"Пароль соответствует политике ${policy.name}.")
    else
      println(s"Пароль не соответствует политике ${policy.name}.")
    allPassed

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

  // функция для проверки политики
  def validatePolicy(policy: passwordPolicy): List[String] =
    val errors = scala.collection.mutable.ListBuffer[String]()    // список для найденных ошибок
    // получаем символы группы после исключения запрещённых
    def allowedCharacters(group: characterGroup): String =
      group.characters.filterNot { character =>
        policy.forbiddenCharacters.contains(character) || (!policy.allowSpaces && character.isWhitespace)
      }
    // минимальная длина должна быть не меньше 1
    if policy.minimumLength < 1 then
      errors += s"""Ошибка в политике "${policy.name}".
      Параметр: minimumLength.
      Причина: минимальная длина должна быть не меньше 1.
      Исправление: задайте minimumLength >= 1."""
    // максимальная длина не должна быть меньше минимальной
    if policy.maximumLength < policy.minimumLength then
      errors += s"""Ошибка в политике "${policy.name}".
      Параметр: maximumLength.
      Причина: максимальная длина меньше минимальной.
      Исправление: увеличьте maximumLength."""
    // длина по умолчанию должна находиться в допустимых пределах
    if policy.defaultLength < policy.minimumLength || policy.defaultLength > policy.maximumLength then
      errors += s"""Ошибка в политике "${policy.name}".
      Параметр: defaultLength.
      Причина: длина по умолчанию выходит за допустимые пределы.
      Исправление: выберите длину от ${policy.minimumLength} до ${policy.maximumLength}."""
    // получаем включённые группы
    val enabledGroups =
      policy.charactersGroups.values.filter(_.enabled).toSeq
    // должна быть включена хотя бы одна группа
    if enabledGroups.isEmpty then
      errors += s"""Ошибка в политике "${policy.name}".
      Параметр: characterGroups.
      Причина: не включена ни одна группа символов.
      Исправление: включите хотя бы одну группу."""
    // проверяем каждую группу
    policy.charactersGroups.foreach { case (groupName, group) =>
      // минимальное количество не может быть отрицательным
      if group.minimumCount < 0 then
        errors += s"""Ошибка в политике "${policy.name}".
        Параметр: characterGroups.$groupName.minimumCount.
        Причина: минимальное количество не может быть отрицательным.
        Исправление: задайте значение 0 или больше."""
      // у выключенной группы не должно быть обязательных символов
      if !group.enabled && group.minimumCount > 0 then
        errors += s"""Ошибка в политике "${policy.name}".
        Параметр: characterGroups.$groupName.
        Причина: группа выключена, но для неё задано обязательное количество символов.
        Исправление: включите группу или установите minimumCount = 0."""
      if group.enabled then
        // после исключения запрещённых группа не должна быть пустой
        if allowedCharacters(group).isEmpty then
          errors += s"""Ошибка в политике "${policy.name}".
          Параметр: characterGroups.$groupName.
          Причина: после исключения запрещённых символов группа стала пустой.
          Исправление: добавьте разрешённые символы или измените forbiddenCharacters."""
    }
    // сумма обязательных символов не должна превышать максимум
    val requiredCount = enabledGroups.map(_.minimumCount).filter(_ > 0).sum
    if requiredCount > policy.maximumLength then
      errors += s"""Ошибка в политике "${policy.name}".
      Параметр: minimumCount.
      Причина: сумма обязательных символов ($requiredCount) превышает maximumLength (${policy.maximumLength}).
      Исправление: уменьшите minimumCount или увеличьте maximumLength."""
    // проверяем количество уникальных символов при запрете повторений
    val availableCharacters = enabledGroups.flatMap(group => allowedCharacters(group)).distinct
    if !policy.allowRepeatedCharacters && availableCharacters.length < policy.maximumLength then
      errors += s"""Ошибка в политике "${policy.name}".
      Параметр: allowRepeatedCharacters.
      Причина: уникальных доступных символов (${availableCharacters.length}) недостаточно для максимальной длины ${policy.maximumLength}.
      Исправление: разрешите повторения или увеличьте набор символов."""
    // максимум одинаковых символов подряд должен быть не меньше 1
    if policy.maximumConsecutiveIdenticalCharacters < 1 then
      errors += s"""Ошибка в политике "${policy.name}".
      Параметр: maximumConsecutiveIdenticalCharacters.
      Причина: значение должно быть не меньше 1.
      Исправление: задайте значение 1 или больше."""
    errors.toList
  // проверяем все политики при запуске
  val validationResults = config.policies.map {
    case (name, currentPolicy) =>
      name -> validatePolicy(currentPolicy)
  }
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
  validationResults.values.flatten.foreach { error =>
    println(error)
    writeLog("ERROR", error.replaceAll("\\s+", " "))
  }
  // проверяем наличие политики по умолчанию
  if !config.policies.contains(config.defaultPolicy) then
    println(s"""Ошибка конфигурации.
      Параметр: defaultPolicy.
      Причина: политика "${config.defaultPolicy}" отсутствует в списке policies.
      Исправление: добавьте эту политику или укажите существующее название.""")

  var running = true
  while running do
    print("> ")
    val input = StdIn.readLine()
    val trimmed = input.trim    // убираем лишние пробелы в начале и конце строки
    // разделяем строку на части
    trimmed.split("\\s+") match
      case Array("help") =>
        println("Доступные команды:")
        println("policies      - список доступных политик")
        println("show-policy [name]   - информация о политике")
        println("generate [policy] [--lenght N]     - сгенерировать пароль по выбранной политике")
        println("check [policy]         - проверка пароля")
        println("reload        - перезагрузка конфигурации")
        println("create-policy - создание политики")
        println("exit          - завершить программу")

      case Array("policies") =>
        println("Доступные политики:")
        println("Название     Длина     Описание")
        config.policies.toSeq.sortBy(_._1).foreach {
          case (name, policy) =>
            val length = s"${policy.minimumLength}–${policy.maximumLength}"
            println(f"$name%-12s $length%-10s ${policy.description}%s")
          }

      case Array("show-policy", policyName) =>
        config.policies.get(policyName) match
          case Some(policy) =>
            showPolicy(policy)
          case None =>
            println("Политика не найдена")

      case Array("check", policyName) =>
        config.policies.get(policyName) match
          case Some(policy) =>
            writeLog("INFO", s"Запрос на проверку пароля: policy=$policyName")
            print("Введите пароль: ")
            val password = StdIn.readLine()
            val passed = checkPassword(policy, password)
            val result = if passed then "success" else "failed"
            writeLog("INFO", s"Выполнена проверка: policy=$policyName, result=$result")
          case None =>
            println(s"Политика '$policyName' не найдена.")
            writeLog("WARN", s"Проверка: политика '$policyName' не найдена.")

      case Array("check") =>
        println("Укажите название политики.")
        println("Пример: check default")

      case Array("check", _*) =>
        println("Неверный формат команды.")
        println("Пример: check default")
        writeLog("WARN", "Не указано имя политики для команды check")

      case Array("generate") =>
        generateFor(config.defaultPolicy, None)

      case Array("generate", policyName) =>
        generateFor(policyName, None)

      case Array("generate", "--length", lengthText) =>
        generateWithLength(config.defaultPolicy, lengthText)

      case Array("generate", policyName, "--length", lengthText) =>
        generateWithLength(policyName, lengthText)

      case Array("generate", _*) =>
        println("Неверный формат команды.")
        println("Пример: generate default --length 24")
        writeLog("WARN", "Некорректные параметры команды generate")

      case Array("reload") =>
        writeLog("INFO", "Запрос на перезагрузку конфигурации")
        try
          // загружаем новую конфигурацию во временную переменную
          val newConfig = policyConfig.load("config.json")
          // проверяем все новые политики
          val validationResults = newConfig.policies.map {
            case (name, policy) =>
              name -> validatePolicy(policy)
          }
          // получаем список политик с ошибками
          val newInvalidPolicies = validationResults.collect {
            case (name, errors) if errors.nonEmpty => name
          }.toSet
          // выводим найденные ошибки
          validationResults.values.flatten.foreach(println)
          // проверяем политику по умолчанию
          val defaultPolicyExists = newConfig.policies.contains(newConfig.defaultPolicy)
          if !defaultPolicyExists then
            println(s"Ошибка: политика '${newConfig.defaultPolicy}' не найдена.")
          // проверяем всю конфигурацию
          if newConfig.policies.nonEmpty &&
            newInvalidPolicies.isEmpty &&
            defaultPolicyExists then
            // заменяем старую конфигурацию новой
            config = newConfig
            invalidPolicies = newInvalidPolicies
            println("Конфигурация успешно перезагружена.")
            writeLog("INFO", "Конфигурация успешно перезагружена")
          else
            println("Новая конфигурация содержит ошибки.")
            println("Продолжаем использовать предыдущую конфигурацию.")
            writeLog("ERROR", "Перезагрузка отклонена: ошибки в конфигурации")
        catch
          case error: Exception =>
            println(s"Ошибка перезагрузки: ${error.getMessage}")
            println("Продолжаем использовать предыдущую конфигурацию.")
            writeLog("ERROR", s"Ошибка перезагрузки: ${error.getMessage}")

      case Array("exit") =>
            running = false

      case Array(command) =>
        println("Неизвестная команда")
        writeLog("WARN", s"Неизвестная команда")

  println("Программа завершена.")