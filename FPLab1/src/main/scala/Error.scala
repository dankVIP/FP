enum CommandError:
  case emptyInput   // пользователь ничего не ввел
  case unknownCommand(name: String)   // команда не сущ.
  case invalidArguments(name: String)   // неправильный аргумент команды
  case missingPolicyName(name: String)   // не указ. название политики
  case invalidLength(value: String)   // неправ. длина

enum passwordError:
  case policyNotFound(name: String)   // политика не найдена
  case invalidPolicy(name: String)   //политика содержит ошибку
  case invalidLength(length: Int, min: Int, max: Int)   //неправильная длина пароля
  case noEnabledGroups   // нет включенных групп символов
  case invalidGroupSettings   // неправильные настройки группы
  case insufficientLength(required: Int, actual: Int)   // длины недостаточно для обязательных символов
  case noAvailableCharacters   // нет доступных символов
  case insufficientUniqueCharacters   // недостаточно уникальных символов
  case invalidConsecutiveLimit   // неправ. огр. повторений подряд
  case generationFailed   // не удалось сгенерировать пароль

enum policyError:
  case invalidMinimumLength
  case invalidMaximumLength
  case invalidDefaultLength(min: Int, max: Int)
  case noEnabledGroups
  case negativeMinimumCount(groupName: String)
  case disabledRequiredGroup(groupName: String)
  case emptyGroup(groupName: String)
  case tooManyRequiredCharacters(required: Int, maximum: Int)
  case insufficientUniqueCharacters(available: Int, required: Int)
  case invalidConsecutiveLimit

enum configError:
  case fileNotFound(path: String)   // файл конф. не найден
  case readFailed(path: String, reason: String)   // не удалось прочитать файл
  case invalidJson(reason: String)   // неправильный json
  case invalidStructure(reason: String)   // неправильные типы или отсутств. поля
  case noPolicies   // конф. не содержит политик
  case missingDefaultPolicy(name: String)   // политика по умолч. отсутств.
  case invalidPolicies(errors: Map[String, List[policyError]])   // политика содержит ошибку/ки

enum logError:
  case writeFailed(path: String, reason: String)