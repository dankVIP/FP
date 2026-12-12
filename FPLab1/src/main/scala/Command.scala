// все команды пользователя
enum Command:
  case help
  case policies
  case showPolicy(policyName: String)
  case generate(policyName: Option[String], length: Option[Int])
  case check(policyName: String)
  case reload
  case createPolicy
  case exit

case class menuItem (
  name: String,
  description: String,
  // возвращ. команду или конкретную ошибку
  parse: List[String] => Either[CommandError, Command]
)

object commandParser:
  // для каждой команды задаем название, описание и правило обработки аргументов
  val menu = List(
    menuItem("help", "вывод доступных команд", {
      case Nil => Right(Command.help)
      case _ => Left(CommandError.invalidArguments("help"))
    }),

    menuItem("policies", "список доступных политик", {
      case Nil => Right(Command.policies)
      case _ => Left(CommandError.invalidArguments("policies"))
    }),

    menuItem("show-policy", "[name] - информация о политике", {
      case name :: Nil => Right(Command.showPolicy(name))
      case Nil => Left(CommandError.missingPolicyName("show-policy"))
      case _ => Left(CommandError.invalidArguments("show-policy"))
    }),

    menuItem("generate", "[policy] [--length N] - сгенерировать пароль по выбранной политике", {
      case Nil =>
        Right(Command.generate(None, None))

      case "--length" :: length :: Nil =>
        length.toIntOption
          .toRight(CommandError.invalidLength(length))
          .map(n => Command.generate(None, Some(n)))

      case name :: Nil if name != "--length" =>
        Right(Command.generate(Some(name), None))

      case name :: "--length" :: length :: Nil if name != "--length" =>
        length.toIntOption
          .toRight(CommandError.invalidLength(length))
          .map(n => Command.generate(Some(name), Some(n)))

      case _ =>
        Left(CommandError.invalidArguments("generate"))
    }),

    menuItem("check", "[policy] - проверка пароля", {
      case name :: Nil => Right(Command.check(name))
      case Nil => Left(CommandError.missingPolicyName("check"))
      case _ => Left(CommandError.invalidArguments("check"))
    }),

    menuItem("reload", "перезагрузка конфигурации", {
      case Nil => Right(Command.reload)
      case _ => Left(CommandError.invalidArguments("reload"))
    }),

    menuItem("create-policy", "создание политики", {
      case Nil => Right(Command.createPolicy)
      case _ => Left(CommandError.invalidArguments("create-policy"))
    }),

    menuItem("exit", "завершить программу", {
      case Nil => Right(Command.exit)
      case _ => Left(CommandError.invalidArguments("exit"))
    })
  )

  // принимает строку и находит соотв. menuItem
  def parseCommand(input: String): Either[CommandError, Command] =
    val parts = input.trim.split("\\s+").toList.filter(_.nonEmpty)
    parts match
      case name :: arguments =>
        menu.find(item => item.name == name)
          .toRight(CommandError.unknownCommand(name))
          .flatMap(item => item.parse(arguments))

      case Nil =>
        Left(CommandError.emptyInput)