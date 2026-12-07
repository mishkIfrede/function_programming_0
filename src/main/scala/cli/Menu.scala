package cli
import config.ConfigLoader
import function_programming_0.io.{FilePreview, FileProcessor, FileScanner, Selection}
import function_programming_0.model._
import function_programming_0.policy.{PolicyResolver, PolicyValidator}
import function_programming_0.report.{Logger, Report}
import function_programming_0.policy._

import java.io.File
import java.nio.file.{Files, Path, Paths}
import java.time.LocalDateTime
import scala.util.Try

sealed trait AppError {
  def message: String
}

// Ошибки ввода/парсинга
sealed trait ParseError extends AppError

object ParseError {
  case object EmptyInput extends ParseError {
    val message = "Пустой ввод"
  }

  final case class NotANumber(raw: String) extends ParseError {
    val message = s"Ожидалось число, получено: '$raw'"
  }

  final case class OutOfRange(n: Int, from: Int, to: Int) extends ParseError {
    val message = s"Число $n вне диапазона [$from..$to]"
  }

  case object Canceled extends ParseError { //!
    val message = "Отменено пользователем"
  }
}

// Ошибки домена
sealed trait DomainError extends AppError

object DomainError {

  final case class PolicyNotFound(name: String) extends DomainError {
    val message = s"Политика '$name' не найдена"
  }

  final case class PolicyExists(name: String) extends DomainError {
    val message = s"Политика '$name' уже существует"
  }

  final case class RuleExists(id: String) extends DomainError {
    val message = s"Правило с id '$id' уже существует"
  }

  final case class RuleNotFound(id: String) extends DomainError {
    val message = s"Правило с id '$id' не найдено"
  }

  final case class IncludeNotFound(name: String) extends DomainError {
    val message = s"Включаемая политика '$name' не найдена"
  }

  final case class ValidationFailed(errors: Seq[String]) extends DomainError {
    val message = s"Ошибкa валидации:\n" + errors.map(" - " + _).mkString("\n")
  }
}

// Ошибки ввода/вывода
sealed trait IOError extends AppError

object IOError {
  final case class FileNotFound(path: String) extends IOError {
    val message = s"Файл не найден: $path"
  }

  final case class ReadFailed(path: String, cause: String) extends IOError {
    val message = s"Не удалось прочитать '$path': $cause"
  }

  final case class WriteFailed(path: String, cause: String) extends IOError {
    val message = s"Не удалось записать '$path': $cause"
  }

  final case class ConfigLoadFailed(path: String, cause: String) extends IOError {
    val message = s"Не удалось загрузить конфиг '$path': $cause"
  }

  final case class ConfigSaveFailed(path: String, cause: String) extends IOError {
    val message = s"Не удалось сохранить конфиг '$path': $cause"
  }

  case object NoFilesFound extends IOError { //!
    val message = "Не найдено подходящих файлов"
  }

  final case class ResolveFailed(error: String) extends IOError {
    val message = s"Не удалось переопределить: '$error'"
  }
  final case class Unknown(error: String) extends IOError {
    val message = s"Неизвестна ошибка: '$error'"
  }
}
class AppState(var cfg: AppConfig, val configPath: Path)

// теперь сюда передаётся IO
case class MenuItem[T](name: String, description: String, action: () => IO[Either[AppError, T]])

// теперь сюда передаётся IO, меню выводится тоже отложенно через IO
case class Menues[T](title: String, items: Seq[MenuItem[T]], ioUi: IO_CLI) {
  def printMenu(): IO[Unit] = {
    for {
      _ <- ioUi.printLine(s"=== $title ===")
      _ <- IO.traverse_(items.zipWithIndex) { case (it, i) =>
        ioUi.printLine(s"${i + 1}. ${it.name} — ${it.description}")
      }
      _ <- ioUi.printLine(" q. Выход")
      _ <- ioUi.printLine("====================================================")}
    yield ()
  }
}
// Модель меню - реализует пользовательский интерфейс программы
class Menu(initialConfigPath: Path, ui:UserInterface) {

  // подгружаем конфигурацию
  private val state = new AppState(
    ConfigLoader.load(initialConfigPath).getOrElse(ConfigLoader.defaultConfig),
    initialConfigPath
  )

  // подгружаем IO-адаптер
  private val ioUi = new IO_CLI(ui)

  private val baseDir = Some(Path.of(new File(".").getCanonicalPath))

  private val items: Seq[MenuItem[Unit]] = Seq(
    MenuItem("Показать список политик",        "список всех политик",           () => listPolicies()),
    MenuItem("Показать политику и правила",    "детали одной политики",         () => showPolicy()),
    MenuItem("Создать новую политику",         "добавить политику",             () => createPolicy()),
    MenuItem("Изменить существующую политику", "редактировать политику",        () => editPolicy()),
    MenuItem("Удалить политику",               "удалить политику",              () => deletePolicy()),
    MenuItem("Составить политику из существующих", "композиция политик",        () => composePolicy()),
    MenuItem("Проверить конфигурацию системы", "валидация",                     () => validateConfig()),
    MenuItem("Обработать файлы",               "применить политику к файлам",   () => processFiles(baseDir)),
    MenuItem("Предварительный просмотр",       "анализ без записи",             () => previewMatches()),
    MenuItem("Перезагрузить конфигурацию",     "reload",                        () => reload()),
    MenuItem("Сохранить конфигурацию",         "save",                          () => save())
  )

  val MainMenu = Menues("Главное меню програмы", items, ioUi)

//  private var configPath: Path = initialConfigPath
//  private var cfg: AppConfig = ConfigLoader.load(configPath).getOrElse(ConfigLoader.defaultConfig) // используем пользовательский конфиг, если его нет - конфиг по умолчанию

  def buildProgram(): IO[Unit] = {
    def loop(): IO[Unit] = {
      for {
        _ <- MainMenu.printMenu()
        rawInput <- ioUi.readString("> ")
        _ <- rawInput.trim match {
          case "q" =>
            IO.unit // выход из цикла
          case s =>
            val actionIO: IO[Either[AppError, Unit]] = s.toIntOption
              .filter(n => n >= 1 && n <= items.length)
              .map(n => items(n - 1).action())
              .getOrElse(IO.pure(Left(ParseError.NotANumber(s)))) // при неудаче - поднимаетс ошибка

            actionIO.flatMap {
              case Right(_)  => loop()
              case Left(err) => report(err).flatMap(_ => loop())
            }
        }
      } yield ()
    }

    for {
      _ <- IO(() => Logger.init(Paths.get(state.cfg.settings.logFile))) // инициализируем жжурнал
      _ <- loop()
      _ <- IO(() => Logger.close())
    } yield ()
  }

  // внешняя точка входа в программу (запускает всю цепочку эффектов)
  def run(): Unit = buildProgram().run()
  Logger.close()

  // функция обработки ошибок
  private def report(err: AppError): IO[Unit] = err match {
    case ParseError.Canceled           => ioUi.printLine("Отменено.")
    case ParseError.EmptyInput         => ioUi.printLine("Пустой ввод.")
    case ParseError.NotANumber(raw)    => ioUi.printLine(s"Не число: '$raw'.")
    case ParseError.OutOfRange(n, a, b) => ioUi.printLine(s"$n вне [$a..$b].")
    case DomainError.PolicyNotFound(n) => ioUi.printLine(s"Политика '$n' не найдена.")
    case DomainError.ValidationFailed(es) =>
      ioUi.printLine("Ошибки валидации:").flatMap(_ =>
        IO.traverse_(es)(e => ioUi.printLine(" - " + e))
      )
    case IOError.FileNotFound(p)       => ioUi.printLine(s"Файл не найден: $p")
    case e: IOError                    => ioUi.printLine(s"Ошибка I/O: ${e.message}")
    case e: DomainError                => ioUi.printLine(s"Ошибка: ${e.message}")
  }

  // сохранение файла конфигурации
  private def save(): IO[Either[AppError, Unit]] = IO { () =>
    ConfigLoader.save(state.configPath, state.cfg) match {
      case Right(_) =>
        Logger.info(s"Конфигурация сохранена: ${state.configPath}.")
        Right(())
      case Left(err) =>
        Logger.error(err.message)
        Left(err)
    }
  }

  // перезагрузка конфигурации (при её редактировании пользователем)
  private def reload(): IO[Either[AppError, Unit]] = {
    IO(() => ConfigLoader.load(state.configPath)).flatMap {
      case Right(c) =>
        IO { () =>
          state.cfg = c
          Logger.info("Конфигурация перезагружена.")
          Right(())
        }
      case Left(e) =>
        IO(() => Logger.error(e.message))
          .flatMap(_ => ioUi.printLine(e.message))
          .map(_ => Left(e))
    }
  }
  // Далее - разбор каждой из опций
  // вывод списка существующих политик
  private def listPolicies(): IO[Either[AppError, Unit]] = {
    val sortedPolicies = state.cfg.policies.toList.sortBy(_._1)
    for {
      _ <- ioUi.printLine("Список всех политик:")
      _ <- IO.traverse_(sortedPolicies) { case (name, p) =>
        ioUi.printLine(s" - $name: ${p.description} (правила=${p.rules.size}, включения=${p.includes.mkString(",")})")
      }}
    yield Right(())
  }
  // обзор конкретной политики
  private def showPolicy(): IO[Either[AppError, Unit]] = {
    for {
      rawName <- ioUi.readString("Введите имя политики: ")
      name = rawName.trim
      result <- state.cfg.policies.get(name) match {
        case None => IO.pure(Left(DomainError.PolicyNotFound(name)))
        case Some(p) =>
          for {
            _ <- ioUi.printLine(s"Политика '$name': ${p.description}")
            _ <- if (p.includes.nonEmpty) ioUi.printLine(s"Включает: ${p.includes.mkString(", ")}") else IO.unit
            _ <- ioUi.printLine("Собственные правила:")
            _ <- IO.traverse_(p.rules) { r =>
              for {
                _ <- ioUi.printLine(s"  [${if (r.active) "x" else " "}] id=${r.id} name=${r.name} prio=${r.priority}")
                _ <- ioUi.printLine(s"      desc: ${r.description}")
                _ <- ioUi.printLine(s"      search: ${r.search}")
                _ <- ioUi.printLine(s"      replace: ${r.replacement}")}
              yield ()
            }
          } yield Right(())
      }
    } yield result
  }
  // создание политики
  private def createPolicy(): IO[Either[AppError, Unit]] = {
    for {
      rawName <- ioUi.readString("Введите имя новой политики: ")
      name = rawName.trim
      result <-
        if (name.isEmpty) {
          IO.pure(Left(DomainError.PolicyNotFound(name)))
        } else if (state.cfg.policies.contains(name)) {
          IO.pure(Left(DomainError.PolicyExists(name)))
        } else {
          for {
            rawDesc <- ioUi.readString("Введите описание политики: ")
            desc = rawDesc.trim
            _ <- IO { () => // изменение состояния и логирование теперь тоже в IO
              state.cfg = state.cfg.copy(policies = state.cfg.policies + (name -> Policy(name, desc)))
              Logger.info(s"Создана политика: $name.")
            }
            _ <- ioUi.printLine("Для добавления правил или включения других политик перейдите в режим 'Изменить политику'.")
            // сохранение результата
            saveRes <- save()
          } yield saveRes
        }
    } yield result
  }

  // редактирование существующей политики
  private def editPolicy(): IO[Either[AppError, Unit]] = {
    for {
      rawName <- ioUi.readString("Введите имя политики для изменения: ")
      name = rawName.trim
      exists <- IO(() => state.cfg.policies.contains(name))
      result <-
        if (!exists) {
          IO.pure(Left(DomainError.PolicyNotFound(name)))
        } else {
          // обновление актуальной версии политики в state.cfg
          def updateCurrentPolicy(f: Policy => Policy): IO[Unit] = IO { () =>
            state.cfg.policies.get(name).foreach { currentP =>
              state.cfg = state.cfg.copy(policies = state.cfg.policies + (name -> f(currentP)))
            }
          }

          def editDescription(): IO[Either[AppError, Unit]] = {
            for {
              rawDesc <- ioUi.readString("Введите новое описание: ")
              d = rawDesc.trim
              _ <- updateCurrentPolicy(_.copy(description = d))
              _ <- ioUi.printLine("Описание политики успешно изменено.")
            } yield Right(())
          }

          def addRule(): IO[Either[AppError, Unit]] = {
            readRule().flatMap {
              case Left(err) => IO.pure(Left(err))
              case Right(r) =>
                IO(() => state.cfg.policies.get(name)).flatMap {
                  case None => IO.pure(Left(DomainError.PolicyNotFound(name)))
                  case Some(currentP) =>
                    if (currentP.rules.exists(_.id == r.id)) {
                      IO.pure(Left(DomainError.PolicyExists(r.id)))
                    } else {
                      for {
                        _ <- updateCurrentPolicy(p => p.copy(rules = p.rules :+ r))
                        _ <- IO(() => Logger.info(s"Добавлено правило ${r.id} в политику $name."))
                      } yield Right(())
                    }
                }
            }
          }

          def deleteRule(): IO[Either[AppError, Unit]] = {
            for {
              rawId <- ioUi.readString("Введите id правила: ")
              id = rawId.trim
              _ <- updateCurrentPolicy(p => p.copy(rules = p.rules.filterNot(_.id == id)))
              _ <- IO(() => Logger.info(s"Удалено правило $id из политики $name."))
            } yield Right(())
          }

          def changeActive(): IO[Either[AppError, Unit]] = {
            for {
              rawId <- ioUi.readString("Введите id правила: ")
              id = rawId.trim
              _ <- updateCurrentPolicy(p =>
                p.copy(rules = p.rules.map(r => if (r.id == id) r.copy(active = !r.active) else r))
              )
              _ <- IO(() => Logger.info(s"Переключена активность правила $id в $name."))
            } yield Right(())
          }

          def addInclude(): IO[Either[AppError, Unit]] = {
            for {
              rawInc <- ioUi.readString("Введите имя включаемой политики: ")
              inc = rawInc.trim
              incExists <- IO(() => state.cfg.policies.contains(inc))
              res <-
                if (!incExists) {
                  IO.pure(Left(DomainError.PolicyNotFound(inc)))
                } else {
                  for {
                    _ <- updateCurrentPolicy { p =>
                      if (inc.nonEmpty && !p.includes.contains(inc)) p.copy(includes = p.includes :+ inc)
                      else p
                    }
                    _ <- IO(() => Logger.info(s"Политика с именем $inc включена в политику с именем $name."))
                  } yield Right(())
                }
            } yield res
          }

          def deleteInclude(): IO[Either[AppError, Unit]] = {
            for {
              rawInc <- ioUi.readString("Введите имя исключаемой политики: ")
              inc = rawInc.trim
              incExists <- IO(() => state.cfg.policies.contains(inc))
              res <-
                if (!incExists) {
                  IO.pure(Left(DomainError.PolicyNotFound(inc)))
                } else {
                  for {
                    _ <- updateCurrentPolicy(p => p.copy(includes = p.includes.filterNot(_ == inc)))
                    _ <- IO(() => Logger.info(s"Политика с именем $inc исключена из политики с именем $name."))
                  } yield Right(())
                }
            } yield res
          }

          // Вложенное меню редактирования политики
          val editItems: Seq[MenuItem[Unit]] = Seq(
            MenuItem("Изменить описание", "---", () => editDescription()),
            MenuItem("Добавить правило", "---", () => addRule()),
            MenuItem("Удалить правило", "---", () => deleteRule()),
            MenuItem("Переключить активность правила", "---", () => changeActive()),
            MenuItem("Добавить включение (include)", "---", () => addInclude()),
            MenuItem("Удалить включение (include)", "---", () => deleteInclude())
          )

          val sub = Menues(s"Редактирование политики '$name'", editItems, ioUi)

          def editLoop(): IO[Unit] = {
            for {
              _ <- sub.printMenu()
              raw <- ioUi.readString("> ")
              _ <- raw.trim match {
                case "q" => IO.unit
                case s =>
                  s.toIntOption.filter(n => n >= 1 && n <= editItems.length) match {
                    case None =>
                      ioUi.printLine("Неверный выбор").flatMap(_ => editLoop())
                    case Some(n) =>
                      editItems(n - 1).action().flatMap {
                        case Right(_)  => editLoop()
                        case Left(err) => report(err).flatMap(_ => editLoop())
                      }
                  }
              }
            } yield ()
          }

          for {
            _ <- editLoop()
            saveRes <- save()
          } yield saveRes
        }
    } yield result
  }
  // удаление политики
  private def deletePolicy(): IO[Either[AppError, Unit]] = {
    for {
      rawName <- ioUi.readString("Введите имя политики для удаления: ")
      name = rawName.trim
      result <-
        if (state.cfg.policies.contains(name)) {
          for {
            _ <- IO { () =>
              state.cfg = state.cfg.copy(policies = state.cfg.policies - name)
              Logger.info(s"Удалена политика: $name.")
            }
            saveRes <- save()
          } yield saveRes
        } else {
          IO.pure(Left(DomainError.PolicyNotFound(name)))
        }
    } yield result
  }
  // создание составной политики из существующих
  private def composePolicy(): IO[Either[AppError, Unit]] = {
    for {
      rawName <- ioUi.readString("Введите имя новой составной политики: ")
      name = rawName.trim
      result <-
        if (name.isEmpty || state.cfg.policies.contains(name)) {
          IO.pure(Left(DomainError.PolicyNotFound(name)))
        } else {
          for {
            _ <- ioUi.printLine("Доступные для включения политики: " + state.cfg.policies.keys.mkString(", "))
            rawInc <- ioUi.readString("Введите имена включаемых политик через запятую: ")
            inc = rawInc.split(",").map(_.trim).filter(_.nonEmpty).toList
            missing = inc.filterNot(state.cfg.policies.contains)
            _ <- if (missing.nonEmpty) {
              ioUi.printLine(s"Не найдены политики, вследствие чего не будут добавлены: ${missing.mkString(", ")}.")
            } else {
              IO.unit
            }
            rawDesc <- ioUi.readString("Введите описание составляемой политики: ")
            desc = rawDesc.trim
            _ <- IO { () =>
              state.cfg = state.cfg.copy(policies = state.cfg.policies + (name -> Policy(name, desc, Nil, inc)))
              Logger.info(s"Создана составная политика: $name (включения=${inc.mkString(",")}).")
            }
            saveRes <- save()
          } yield saveRes
        }
    } yield result
  }
  // создание нового правила (используется в createPolicy())
  private def readRule(): IO[Either[AppError, Rule]] = {

    // выбор метода поиска
    def chooseSearch(ruleName: String): IO[Option[SearchMethod]] = {
      def _exact(): IO[Either[AppError, SearchMethod]] =
        ioUi.readString("Введите значение: ").map(raw => Right(SearchMethod.Exact(raw.trim)))

      def _regex(): IO[Either[AppError, SearchMethod]] =
        for {
          expr <- ioUi.readString("Введите выражение: ")
          flag <- ioUi.readString("Флаг (напр. i для регистронезависимости): ")
        } yield Right(SearchMethod.Regex(expr.trim, flag.trim))

      def _dictionary(): IO[Either[AppError, SearchMethod]] =
        ioUi.readString("Введите значения через | : ").map { raw =>
          val list = raw.split("\\|").map(_.trim).filter(_.nonEmpty).toList // разделение строки по вертикальной черте
          Right(SearchMethod.Dictionary(list))
        }

      def _builtin(): IO[Either[AppError, SearchMethod]] =
        for {
          _ <- ioUi.printLine("Имеющиеся встроенные типы: email, phone, ipv4, url, password, token")
          raw <- ioUi.readString("Введите необходимый тип: ")
        } yield Right(SearchMethod.Builtin(raw.trim))

      val searchItems: Seq[MenuItem[SearchMethod]] = Seq(
        MenuItem("Точное значение", "---", () => _exact()),
        MenuItem("Регулярное выражение", "---", () => _regex()),
        MenuItem("Словарь значений", "---", () => _dictionary()),
        MenuItem("Встроенный тип данных", "---", () => _builtin())
      )

      val searchMenu = Menues(s"Добавление типа поиска для правила '$ruleName'", searchItems, ioUi)

      def loop(current: Option[SearchMethod]): IO[Option[SearchMethod]] = {
        for {
          _ <- searchMenu.printMenu()
          raw <- ioUi.readString("> ")
          res <- raw.trim match {
            case "q" => IO.pure(current)
            case s =>
              s.toIntOption.filter(n => n >= 1 && n <= searchItems.length) match {
                case None =>
                  ioUi.printLine("Неверный выбор").flatMap(_ => loop(current))
                case Some(n) =>
                  searchItems(n - 1).action().flatMap {
                    case Right(sm) => IO.pure(Some(sm)) // loop(Some(sm)) - выодим из цикла при выборе опции
                    case Left(err) => ioUi.printLine(s"Ошибка: $err").flatMap(_ => loop(current))
                  }
              }
          }
        } yield res
      }

      loop(None)
    }

    // выбор типа замены
    def chooseReplacement(ruleName: String): IO[Option[Replacement]] = {
      def _constant(): IO[Either[AppError, Replacement]] =
        ioUi.readString("Введите значение: ").map(raw => Right(Replacement.Constant(raw.trim)))

      def _mask(): IO[Either[AppError, Replacement]] =
        for {
          pRaw <- ioUi.readString("Введите кол-во символов, которое не будет маскироваться в начале: ")
          sRaw <- ioUi.readString("Введите кол-во символов, которое не будет маскироваться в конце: ")
          p = Try(pRaw.trim.toInt).getOrElse(0)
          s = Try(sRaw.trim.toInt).getOrElse(0)
        } yield Right(Replacement.Mask(p, s))

      def _alias(): IO[Either[AppError, Replacement]] =
        ioUi.readString("Введите начало псевдонима: ").map(raw => Right(Replacement.Alias(raw.trim)))

      def _fromlist(): IO[Either[AppError, Replacement]] =
        ioUi.readString("Введите значения через | : ").map { raw =>
          val list = raw.split("\\|").map(_.trim).filter(_.nonEmpty).toList
          Right(Replacement.FromList(list))
        }

      val replaceItems: Seq[MenuItem[Replacement]] = Seq(
        MenuItem("Замена константой", "---", () => _constant()),
        MenuItem("Удаление поля", "---", () => IO.pure(Right(Replacement.Delete))),
        MenuItem("Маскирование", "---", () => _mask()),
        MenuItem("Замена псевдонимом", "---", () => _alias()),
        MenuItem("Замена значением из списка", "---", () => _fromlist())
      )

      val replaceMenu = Menues(s"Добавление типа замены для правила '$ruleName'", replaceItems, ioUi)

      def loop(current: Option[Replacement]): IO[Option[Replacement]] = {
        for {
          _ <- replaceMenu.printMenu()
          raw <- ioUi.readString("> ")
          res <- raw.trim match {
            case "q" => IO.pure(current)
            case s =>
              s.toIntOption.filter(n => n >= 1 && n <= replaceItems.length) match {
                case None =>
                  ioUi.printLine("Неверный выбор").flatMap(_ => loop(current))
                case Some(n) =>
                  replaceItems(n - 1).action().flatMap {
                    case Right(r)  => IO.pure(Some(r))  // loop(Some(r)) - выходим из цикла при выборе опции
                    case Left(err) => ioUi.printLine(s"Ошибка: $err").flatMap(_ => loop(current))
                  }
              }
          }
        } yield res
      }

      loop(None)
    }

    // итоговая сборка правила
    for {
      _ <- ioUi.printLine("Создание нового правила")
      id <- ioUi.readString("Введите id правила (уникальный): ")
      result <-
        if (id.isEmpty) {
          IO.pure(Left(ParseError.EmptyInput))
        } else {
          for {
            rawName <- ioUi.readString("Введите имя правила: ")
            name = rawName.trim
            rawDesc <- ioUi.readString("Введите описание правила: ")
            desc = rawDesc.trim
            searchOpt <- chooseSearch(name)
            replOpt <- chooseReplacement(name)
            rawPrio <- ioUi.readString("Введите приоритет правила в виде числа (по умолчанию 0): ")
            prio = Try(rawPrio.trim.toInt).getOrElse(0)
            rawActive <- ioUi.readString("Ваше правило активно на данный момент? (y/n): ")
            active = rawActive.trim.toLowerCase.startsWith("y")
          } yield (searchOpt, replOpt) match {
            case (Some(s), Some(r)) => Right(Rule(id, name, desc, s, r, prio, active))
            case _                  => Left(ParseError.Canceled)
          }
        }
    } yield result
  }

  // проверка конфигурации
  private def validateConfig(): IO[Either[AppError, Unit]] = {
    for {
      errs <- IO(() => PolicyValidator.validate(state.cfg)) // PolicyValidator... тоже обёрнут в IO
      _ <- if (errs.isEmpty) {
        ioUi.printLine("Конфигурация корректна.")
      } else {
        for {
          _ <- ioUi.printLine("Обнаружены проблемы:")
          _ <- IO.traverse_(errs)(e => ioUi.printLine(" - " + e))
        } yield ()
      }
      _ <- IO(() => Logger.info(s"Проверка конфигурации: ошибок=${errs.size}."))
    } yield Right(())
  }

  // выбор предмета обработки - файл(ы) или каталог (используется в previewMatches() и processFiles())
  private def chooseSelection(): IO[Either[AppError, (Selection, Option[Path])]] = {

    def _singlefile(): IO[Either[AppError, (Selection, Option[Path])]] = {
      ioUi.readString("Введите путь: ").map { raw =>
        val p = Paths.get(raw.trim)
        Right(Selection.SingleFile(p) -> None)
      }
    }

    def _multiplefiles(): IO[Either[AppError, (Selection, Option[Path])]] = {
      ioUi.readString("Введите пути через ; : ").map { raw =>
        val ps = raw.split(";").map(_.trim).filter(_.nonEmpty).map(Paths.get(_)).toList
        Right(Selection.MultipleFiles(ps) -> None)
      }
    }

    def _directory1(): IO[Either[AppError, (Selection, Option[Path])]] = {
      ioUi.readString("Введите каталог: ").map { raw =>
        val p = Paths.get(raw.trim)
        Right(Selection.Directory(p, recursive = false) -> Some(p))
      }
    }

    def _directory2(): IO[Either[AppError, (Selection, Option[Path])]] = {
      ioUi.readString("Введите каталог: ").map { raw =>
        val p = Paths.get(raw.trim)
        Right(Selection.Directory(p, recursive = true) -> Some(p))
      }
    }

    val chooseSelItems: Seq[MenuItem[(Selection, Option[Path])]] = Seq(
      MenuItem("Один файл", "---", () => _singlefile()),
      MenuItem("Несколько файлов (вводятся через ;)", "---", () => _multiplefiles()),
      MenuItem("Каталог (без вложенний)", "---", () => _directory1()),
      MenuItem("Каталог (с вложениями)", "---", () => _directory2())
    )

    val chooseSelMenu = Menues("Добавление источника текста для обработки", chooseSelItems, ioUi)

    for {
      _ <- chooseSelMenu.printMenu()
      rawInput <- ioUi.readString("> ")
      result <- rawInput.trim match {
        case "q" =>
          IO.pure(Left(ParseError.Canceled))
        case s =>
          s.toIntOption
            .filter(n => n >= 1 && n <= chooseSelItems.length)
            .map(n => chooseSelItems(n - 1).action())
            .getOrElse(IO.pure(Left(ParseError.EmptyInput)))
      }
    } yield result
  }
  // ввод имени политики (используется в previewMatches() и processFiles())
  private def selectPolicy(): IO[Either[AppError, String]] = {
    for {
      policiesKeys <- IO(() => state.cfg.policies.keys.mkString(", "))
      _ <- ioUi.printLine("Доступные политики: " + policiesKeys)
      rawName <- ioUi.readString("Введите имя политики: ")
      name = rawName.trim
      exists <- IO(() => state.cfg.policies.contains(name))
      result = if (exists) Right(name) else Left(DomainError.PolicyNotFound(name))
    } yield result
  }

  // переопределение правила (используется в previewMatches() и processFiles())
  private def resolveOrReport(name: String): IO[Either[AppError, function_programming_0.policy.ResolvedPolicy]] = {
    IO(() => PolicyResolver.resolve(name, state.cfg.policies).left.map(str => IOError.ResolveFailed(str)))
  }

  // анализ всех файлов и предпоказ совпадений
  private def previewMatches(): IO[Either[AppError, Unit]] = {
    selectPolicy().flatMapEither { (pol: String) =>
      resolveOrReport(pol).flatMapEither { (resolved: ResolvedPolicy) =>
        chooseSelection().flatMapEither { (selection: (Selection, Option[Path])) =>
          for {
            files <- IO { () =>
              FileScanner.scan(
                selection._1,
                state.cfg.settings.allowedExtensions,
                Paths.get(state.cfg.settings.outputDir)
              )
            }
            res <- if (files.isEmpty) {
              IO.pure(Left(IOError.NoFilesFound))
            } else {
              previewFiles(files, resolved)
            }
          } yield res
        }
      }
    }
  }
  // анализ файлов на совпадения и конфликты
  private def previewFiles(files: Seq[Path], resolved: ResolvedPolicy): IO[Either[AppError, Unit]] = {
    for {
      _ <- ioUi.printLine(s"Найдено файлов: ${files.size}. Анализ...")
      _ <- IO.traverse_(files) { f =>
        IO(() => FileProcessor.analyze(f, resolved.rules)).flatMap {
          case Right(prev) =>
            for {
              _ <- ioUi.printLine(s"\n- Файл: ${f.getFileName}.")
              _ <- ioUi.printLine(s"  Найдено совпадений: ${prev.matches.size}, конфликтов: ${prev.conflicts.size}.")
              _ <- IO.traverse_(prev.matches.take(20)) { m =>
                ioUi.printLine(s"    [${m.rule.id}] позиция ${m.start}-${m.end} (len=${m.end - m.start}).")
              }
              _ <- if (prev.matches.size > 20) {
                ioUi.printLine(s"    ... и ещё ${prev.matches.size - 20}.")
              } else {
                IO.unit
              }
            } yield ()
          case Left(e) =>
            ioUi.printLine(s"- Файл ${f.getFileName}: $e.")
        }
      }
    } yield Right(())
  }

  // прогон файлов - анализ, совпадения, конфликты...
  private def processFiles(baseDir: Option[Path]): IO[Either[AppError, Unit]] = {
    selectPolicy().flatMapEither { (pol: String) =>
      resolveOrReport(pol).flatMapEither { (resolved: ResolvedPolicy) =>
        chooseSelection().flatMapEither { (selection: (Selection, Option[Path])) =>
          for {
            // чтение актуальных настроек и сканирование файлов внутри IO
            scanRes <- IO { () =>
              val outDir = Paths.get(state.cfg.settings.outputDir).toAbsolutePath.normalize()
              val files = FileScanner.scan(selection._1, state.cfg.settings.allowedExtensions, outDir)
              (outDir, files)
            }
            (outDir, files) = scanRes
            res <- if (files.isEmpty) {
              IO.pure(Left(IOError.NoFilesFound))
            } else {
              processFilesInner(pol, resolved, files, outDir, baseDir)
            }
          } yield res
        }
      }
    }
  }
 // внутренняя функция сканирования файлов
  private def processFilesInner(
                                 pol: String,
                                 resolved: ResolvedPolicy,
                                 files: List[Path],
                                 outDir: Path,
                                 baseDir: Option[Path]
                               ): IO[Either[AppError, Unit]] = {

    // вывод деталей по выбранному файлу
    def showFileDetails(ok: List[(Path, FilePreview)], idx: String): IO[Unit] = {
      val selected = Try(idx.trim.toInt).toOption.filter(i => i >= 1 && i <= ok.size)
      selected match {
        case None => IO.unit
        case Some(i) =>
          val (f, p) = ok(i - 1)
          for {
            _ <- ioUi.printLine(s"Файл: $f.")
            _ <- IO.traverse_(p.matches) { m =>
              ioUi.printLine(s"  [${m.rule.id}] позиция=${m.start}-${m.end} длина=${m.end - m.start}")
            }
            _ <- IO.traverse_(p.conflicts) { c =>
              ioUi.printLine(s"  конфликт позиция=${c.start}-${c.end}: ${c.matches.map(_.rule.id).mkString(",")}")
            }
          } yield ()
      }
    }

    // выполнение самой обработки и сохранение отчета
    def executeProcessing(ok: List[(Path, FilePreview)], badCount: Int): IO[Either[AppError, Unit]] = {
      for {
        report <- IO { () =>
          Files.createDirectories(outDir)
          val startTime = LocalDateTime.now()
          Logger.info(s"Начало обработки политики '$pol', файлов=${ok.size}.")

          val results = ok.map { case (_, p) =>
            FileProcessor.process(
              p,
              outDir,
              baseDir,
              state.cfg.settings.preserveStructure,
              state.cfg.settings.keepAliasMapping
            )
          }

          val endTime = LocalDateTime.now()
          Logger.info(s"Обработка завершена: успешно=${results.count(_.error.isEmpty)}.")

          val rep = Report.build(resolved, startTime, endTime, results, badCount, outDir)
          val reportPath = outDir.resolve("report.txt")
          Files.write(reportPath, rep.render.getBytes("UTF-8"))
          (rep, reportPath)
        }
        _ <- ioUi.printLine(report._1.render)
        _ <- ioUi.printLine(s"Отчёт об операции сохранён в папке: ${report._2}.")
      } yield Right(())
    }

    // основной цикл выполнения
    for {
      _ <- ioUi.printLine(s"Найдено файлов: ${files.size}. Анализ...")
      previews <- IO(() => files.map(f => f -> FileProcessor.analyze(f, resolved.rules)))
      ok = previews.collect { case (f, Right(p)) => f -> p }
      bad = previews.collect { case (f, Left(e)) => f -> e }

      totalMatches = ok.map(_._2.matches.size).sum
      totalConflicts = ok.map(_._2.conflicts.size).sum

      _ <- ioUi.printLine(s"Всего совпадений: $totalMatches, конфликтов: $totalConflicts.")
      _ <- ioUi.printLine("Показать детали по файлу? Введите номер файла или нажмите Enter для пропуска: ")
      _ <- IO.traverse_(ok.zipWithIndex) { case ((f, p), i) =>
        ioUi.printLine(f"  ${i + 1}%3d) ${f.getFileName} совпадения=${p.matches.size} конфликты=${p.conflicts.size}")
      }
      idx <- ioUi.readString("Введите номер или нажмите Enter для пропуска: ")
      _ <- if (idx.nonEmpty) showFileDetails(ok, idx) else IO.unit

      rawAns <- ioUi.readString("Применить политику и создать копии? (y/n): ")
      ans = rawAns.trim.toLowerCase
      result <- if (!ans.startsWith("y")) {
        ioUi.printLine("Операция отменена.").map(_ => Right(()))
      } else {
        executeProcessing(ok, bad.size)
      }
    } yield result
  }
}