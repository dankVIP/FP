import scala.util.Random
import cats.effect.IO

// проверка отдельной группы символов
case class groupCheck (
  groupName: String,
  minimumCount: Int,
  passed: Boolean
)

// хранение результата всех проверок пароля
case class passwordCheckResult (
  lengthValid: Boolean,
  groupChecks: List[groupCheck],
  allowedCharactersValid: Boolean,
  forbiddenCharactersValid: Boolean,
  forbiddenSubstringsValid: Boolean,
  repeatedValid: Boolean,
  spacesValid: Boolean,
  consecutiveValid: Boolean
):
  // соотв. ли пароль всем требованиям
  def allPassed: Boolean =
    lengthValid &&
    groupChecks.forall(_.passed) &&
    allowedCharactersValid &&
    forbiddenCharactersValid &&
    forbiddenSubstringsValid &&
    repeatedValid &&
    spacesValid &&
    consecutiveValid

object passwordService:
  // генерация пароля через IO
  def generateForIO(config: appConfig, invalidPolicies: Set[String], policyName: String, requestedLength: Option[Int]): IO[Either[passwordError, (passwordPolicy, String)]] =
    IO.delay {
      generateFor(config, invalidPolicies, policyName, requestedLength)
    }

  // функция генерации пароля
  private def generatePassword(policy: passwordPolicy, length: Int): Either[passwordError, String] =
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
    if length < policy.minimumLength || length > policy.maximumLength then
      Left(passwordError.invalidLength(length, policy.minimumLength, policy.maximumLength))

    else if availableGroups.isEmpty then
      Left(passwordError.noEnabledGroups)

    else if invalidGroups then
      Left(passwordError.invalidGroupSettings)

    else if requiredCount > length then
      Left(passwordError.insufficientLength(requiredCount, length))

    else if allCharacters.isEmpty then
      Left(passwordError.noAvailableCharacters)

    else if policy.maximumConsecutiveIdenticalCharacters < 1 then
      Left(passwordError.invalidConsecutiveLimit)

    else if !policy.allowRepeatedCharacters &&
      length > allCharacters.distinct.length then
      Left(passwordError.insufficientUniqueCharacters)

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
      result.toRight(passwordError.generationFailed)


  def checkPassword(policy: passwordPolicy, password: String): passwordCheckResult =
    // проверяем длину
    val lengthValid =
      password.length >= policy.minimumLength &&
        password.length <= policy.maximumLength

    // проверяем обязательные группы символов
    val groupChecks = policy.charactersGroups.toList.collect {
      case (groupName, group) if group.enabled && group.minimumCount > 0 =>
        val count = password.count(character =>
          group.characters.contains(character)
        )
        groupCheck(groupName, group.minimumCount, count >= group.minimumCount)
    }

    // получаем разрешённые символы
    val allowedCharacters = policy.charactersGroups.values
      .filter(_.enabled)
      .flatMap(_.characters)
      .toSet

    val allowedCharactersValid = password.forall { character =>
      allowedCharacters.contains(character) ||
        (policy.allowSpaces && character.isWhitespace)
    }

    // проверяем запрещённые символы
    val forbiddenCharactersValid = password.forall(character =>
      !policy.forbiddenCharacters.contains(character)
    )

    // проверяем запрещённые подстроки
    val forbiddenSubstringsValid =
      !policy.forbiddenSubstrings.exists { substring =>
        substring.nonEmpty && password.contains(substring)
      }

    // проверяем повторения
    val repeatedValid =
      policy.allowRepeatedCharacters ||
        password.toSet.size == password.length

    // проверяем пробелы
    val spacesValid =
      policy.allowSpaces || !password.exists(_.isWhitespace)

    // проверяем одинаковые символы подряд
    var previous: Option[Char] = None
    var consecutiveCount = 0

    val consecutiveValid = password.forall { character =>
      if previous.contains(character) then
        consecutiveCount += 1
      else
        consecutiveCount = 1
      previous = Some(character)
      consecutiveCount <= policy.maximumConsecutiveIdenticalCharacters
    }

    // возвращаем результат всех проверок
    passwordCheckResult(
      lengthValid,
      groupChecks,
      allowedCharactersValid,
      forbiddenCharactersValid,
      forbiddenSubstringsValid,
      repeatedValid,
      spacesValid,
      consecutiveValid
    )

  // генерация по выбранной политике
  private def generateFor(config: appConfig, invalidPolicies: Set[String], policyName: String, requestedLength: Option[Int]): Either[passwordError, (passwordPolicy, String)] = {
    // поиск политики по названию
    config.policies.get(policyName)
      .toRight(passwordError.policyNotFound(policyName))
      .flatMap { policy =>
        // проверка политики на ошибки
        if invalidPolicies.contains(policyName) then
          Left(passwordError.invalidPolicy(policyName))
        else
          val length = requestedLength.getOrElse(policy.defaultLength)
          generatePassword(policy, length)
            .map(password => (policy, password))
      }
  }