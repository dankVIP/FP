case class characterGroup(
   enabled: Boolean,    // включена ли группа
   minimumCount: Int,   // минимальное количество символов
   characters: String      // символы в группе
  )

case class passwordPolicy(
   name: String,    // название
   description: String,    // описание
   minimumLength: Int,    // минимальная длина
   maximumLength: Int,    // максимальная длина
   defaultLength: Int,    // длина для генерации по умолчанию
   charactersGroups: Map[String, characterGroup],    // разрешенные группы символов
   forbiddenCharacters: String,    // запрещенные символы
   allowRepeatedCharacters: Boolean,    // возможность повторения символов
   maximumConsecutiveIdenticalCharacters: Int,    // макс. количество одинаковых символов подряд
   allowSpaces: Boolean,    // использование пробелов
   forbiddenSubstrings: List[String]    // список запрещенных подстрок
  )



























/*
object policies:

  private val lowercase = "abcdefghijklmnopqrstuvwxyz"
  private val uppercase = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
  private val digits = "0123456789"
  private val special = "!@#$%^&*_-+="

  val all: Map[String, passwordPolicy] = Map(
    "default" -> passwordPolicy(
      name = "default",
      description = "Обычный пароль для почты",
      minimumLength = 12,
      maximumLength = 24,
      defaultLength = 16,
      symbolsGroups = Map(
        "lowercase" -> symbolsGroup(true, 1, lowercase),
        "uppercase" -> symbolsGroup(true, 1, uppercase),
        "digits" -> symbolsGroup(true, 1, digits),
        "special" -> symbolsGroup(true, 1, special)
      ),
      forbiddenSymbols = "",
      allowRepeatedSymbols = true,
      maximumConsecutiveIdenticalSymbols = 2,
      allowSpaces = false,
      forbiddenSubstrings = List("root", "admin", "1111")
    ),

    "pin" -> passwordPolicy(
      name = "pin",
      description = "Цифровой PIN-код",
      minimumLength = 4,
      maximumLength = 4,
      defaultLength = 4,
      symbolsGroups = Map(
        "lowercase" -> symbolsGroup(false, 0, lowercase),
        "uppercase" -> symbolsGroup(false, 0, uppercase),
        "digits" -> symbolsGroup(true, 4, digits),
        "special" -> symbolsGroup(false, 0, special)
      ),
      forbiddenSymbols = "",
      allowRepeatedSymbols = true,
      maximumConsecutiveIdenticalSymbols = 2,
      allowSpaces = false,
      forbiddenSubstrings = List("1234", "0000", "3141")
    ),

    "wifi" -> passwordPolicy(
      name = "wifi",
      description = "Пароль для домашнего Wi-Fi",
      minimumLength = 8,
      maximumLength = 20,
      defaultLength = 12,
      symbolsGroups = Map(
        "lowercase" -> symbolsGroup(true, 4, lowercase),
        "uppercase" -> symbolsGroup(true, 2, uppercase),
        "digits" -> symbolsGroup(true, 2, digits),
        "special" -> symbolsGroup(false, 0, special)
      ),
      forbiddenSymbols = "SICO",
      allowRepeatedSymbols = false,
      maximumConsecutiveIdenticalSymbols = 1,
      allowSpaces = false,
      forbiddenSubstrings = List("1111", "0000")
    )
  )
*/