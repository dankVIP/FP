// все команды пользователя
enum command:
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
  parse: List[String] => Either[commandError, command]
)

object commandParser:
  // для каждой команды задаем название, описание и правило обработки аргументов
  val menu = List(
    menuItem("help", "вывод доступных команд", {
      case Nil => Right(command.help)
      case _ => Left(commandError.invalidArguments("help"))
    }),

    menuItem("policies", "список доступных политик", {
      case Nil => Right(command.policies)
      case _ => Left(commandError.invalidArguments("policies"))
    }),

    menuItem("show-policy", "[name] - информация о политике", {
      case name :: Nil => Right(command.showPolicy(name))
      case Nil => Left(commandError.missingPolicyName("show-policy"))
      case _ => Left(commandError.invalidArguments("show-policy"))
    }),

    menuItem("generate", "[policy] [--length N] - сгенерировать пароль по выбранной политике", {
      case Nil =>
        Right(command.generate(None, None))

      case "--length" :: length :: Nil =>
        length.toIntOption
          .toRight(commandError.invalidLength(length))
          .map(n => command.generate(None, Some(n)))

      case name :: Nil if name != "--length" =>
        Right(command.generate(Some(name), None))

      case name :: "--length" :: length :: Nil if name != "--length" =>
        length.toIntOption
          .toRight(commandError.invalidLength(length))
          .map(n => command.generate(Some(name), Some(n)))

      case _ =>
        Left(commandError.invalidArguments("generate"))
    }),

    menuItem("check", "[policy] - проверка пароля", {
      case name :: Nil => Right(command.check(name))
      case Nil => Left(commandError.missingPolicyName("check"))
      case _ => Left(commandError.invalidArguments("check"))
    }),

    menuItem("reload", "перезагрузка конфигурации", {
      case Nil => Right(command.reload)
      case _ => Left(commandError.invalidArguments("reload"))
    }),

    menuItem("create-policy", "создание политики", {
      case Nil => Right(command.createPolicy)
      case _ => Left(commandError.invalidArguments("create-policy"))
    }),

    menuItem("exit", "завершить программу", {
      case Nil => Right(command.exit)
      case _ => Left(commandError.invalidArguments("exit"))
    })
  )

  // принимает строку и находит соотв. menuItem
  def parseCommand(input: String): Either[commandError, command] =
    val parts = input.trim.split("\\s+").toList.filter(_.nonEmpty)
    parts match
      case name :: arguments =>
        menu.find(item => item.name == name)
          .toRight(commandError.unknownCommand(name))
          .flatMap(item => item.parse(arguments))

      case Nil =>
        Left(commandError.emptyInput)