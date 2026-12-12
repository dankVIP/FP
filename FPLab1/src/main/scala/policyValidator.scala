// проверка корректности настроек политик и всей конфигурации
object policyValidator:
  // проверяет политику и возвращает ошибки
  def validatePolicy(policy: passwordPolicy): List[policyError] =
    // искл. запрещ. символы и пробелы если запрещены
    def allowedCharacters(group: characterGroup): String =
      group.characters.filterNot { character =>
        policy.forbiddenCharacters.contains(character) ||
          (!policy.allowSpaces && character.isWhitespace)
      }

    // получаем включённые группы символов
    val enabledGroups =
      policy.charactersGroups.values.filter(_.enabled).toList

    // проверяем ограничения длины пароля
    val lengthErrors: List[policyError] = List(
      Option.when(policy.minimumLength < 1)(policyError.invalidMinimumLength),

      Option.when(policy.maximumLength < policy.minimumLength)(policyError.invalidMaximumLength),

      Option.when(policy.defaultLength < policy.minimumLength || policy.defaultLength > policy.maximumLength
      )(
        policyError.invalidDefaultLength(policy.minimumLength, policy.maximumLength)
      )
    ).flatten // извлекает Some и убирает None

    // проверяем каждую группу символов
    val groupErrors: List[policyError] =
      policy.charactersGroups.toList.flatMap {
        case (groupName, group) =>
          List(Option.when(group.minimumCount < 0)(policyError.negativeMinimumCount(groupName)),

            Option.when(!group.enabled && group.minimumCount > 0)(policyError.disabledRequiredGroup(groupName)),

            Option.when(group.enabled && allowedCharacters(group).isEmpty)(policyError.emptyGroup(groupName))
          ).flatten
      }

    // cумма обязательных символов
    val requiredCount =
      enabledGroups.map(_.minimumCount).filter(_ > 0).sum

    // yникальные доступные символы
    val availableCharacters =
      enabledGroups.flatMap(group => allowedCharacters(group)).distinct

    // gроверяем остальные ограничения
    val otherErrors: List[policyError] = List(
      Option.when(enabledGroups.isEmpty)(policyError.noEnabledGroups),

      Option.when(requiredCount > policy.maximumLength)(policyError.tooManyRequiredCharacters(requiredCount, policy.maximumLength)),

      Option.when(!policy.allowRepeatedCharacters && availableCharacters.length < policy.maximumLength
      )(
        policyError.insufficientUniqueCharacters(availableCharacters.length, policy.maximumLength)),

      Option.when(policy.maximumConsecutiveIdenticalCharacters < 1)(policyError.invalidConsecutiveLimit)
    ).flatten

    // объединяем все найденные ошибки
    lengthErrors ++ groupErrors ++ otherErrors

  // перебирает все политики и возвращ. название политики и список ошибок
  def validatePolicies(config: appConfig): Map[String, List[policyError]] =
    config.policies.map {
      case (name, policy) =>
        name -> validatePolicy(policy)
    }

  // проверяет корректность всей конфигурации
  def validateConfig(config: appConfig): Either[List[configError], appConfig] =
    val invalidPolicies = validatePolicies(config)
      .filter { case (_, errors) => errors.nonEmpty }

    val errors: List[configError] = List(Option.when(config.policies.isEmpty)(configError.noPolicies),

      Option.when(!config.policies.contains(config.defaultPolicy))(configError.missingDefaultPolicy(config.defaultPolicy)),

      Option.when(invalidPolicies.nonEmpty)(configError.invalidPolicies(invalidPolicies))
    ).flatten

    if errors.isEmpty then
      Right(config)
    else
      Left(errors)