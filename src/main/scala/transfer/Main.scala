package transfer

import java.io.File
import scala.io.StdIn

object Main {

  def main(args: Array[String]): Unit = {
    println("Transfer Manager")
    println("Введите help для списка команд")

    val configPath = if (args.length > 0) args(0) else "config.txt"
    val config = loadConfig(configPath)

    Logger.init(config.logFile)
    Logger.log("Запуск приложения")

    var session = Session(None, None, List(), List(), List(), None, None)
    var curConfig = config
    var running = true

    while (running) {
      print("> ")
      val line = StdIn.readLine()

      if (line == null) running = false
      else {
        val trimmed = line.trim
        val spaceIdx = trimmed.indexOf(' ')
        var command = trimmed.toLowerCase
        var argument = ""
        if (spaceIdx >= 0) {
          command = trimmed.substring(0, spaceIdx).toLowerCase
          argument = trimmed.substring(spaceIdx + 1).trim
        }

        val res = handle(command, argument, session, curConfig, configPath)
        if (res eq null) running = false
        else {
          session = res._1
          curConfig = res._2
        }
      }
    }

    Logger.log("Завершение приложения")
  }

  private def loadConfig(path: String): Config = {
    val res = Config.load(path)
    if (res.isLeft) {
      println("Не удалось загрузить конфигурацию: " + res.left.get)
      println("Будут использованы значения по умолчанию")
      Config.defaults
    } else {
      val checked = Config.validate(res.right.get)
      if (checked.isLeft) {
        println("Конфигурация некорректна: " + checked.left.get)
        println("Будут использованы значения по умолчанию")
        Config.defaults
      } else {
        Logger.init(checked.right.get.logFile)
        Logger.log("Конфигурация загружена")
        println("Конфигурация загружена: " + path)
        checked.right.get
      }
    }
  }

  private def handle(command: String, argument: String, session: Session,
                     config: Config, configPath: String): (Session, Config) = {
    if (command == "") {
      (session, config)

    } else if (command == "help") {
      printHelp()
      (session, config)

    } else if (command == "create-set") {
      if (argument == "") {
        println("Использование: create-set <имя набора>")
        (session, config)
      } else {
        println("Создан набор: " + argument)
        Logger.log("Создан набор " + argument)
        (session.copy(setName = Some(argument), sources = Nil, emptyDirs = Nil,
          media = Nil, plan = None), config)
      }

    } else if (command == "add-file") {
      if (session.setName.isEmpty) {
        println("Сначала создайте набор: create-set <имя>")
        (session, config)
      } else if (argument == "") {
        println("Использование: add-file <путь>")
        (session, config)
      } else {
        Sources.addFile(argument, session.sources) match {
          case Left(err) =>
            println("Ошибка: " + err)
            (session, config)
          case Right(files) =>
            println("Добавлен файл: " + new File(argument).getName)
            Logger.log("Добавлен файл " + argument)
            (session.copy(sources = files), config)
        }
      }

    } else if (command == "add-directory") {
      if (session.setName.isEmpty) {
        println("Сначала создайте набор: create-set <имя>")
        (session, config)
      } else if (argument == "") {
        println("Использование: add-directory <путь>")
        (session, config)
      } else {
        Sources.addDirectory(argument, session.sources) match {
          case Left(err) =>
            println("Ошибка: " + err)
            (session, config)
          case Right(files) =>
            val added = files.size - session.sources.size
            val dir = new File(argument)
            val empty = Sources.emptyDirs(dir)
            println("Добавлен каталог: " + argument + ", файлов внутри: " + added +
              ", пустых каталогов: " + empty.size)
            Logger.log("Добавлен каталог " + argument + ", файлов: " + added)
            (session.copy(sources = files, emptyDirs = session.emptyDirs ++ empty), config)
        }
      }

    } else if (command == "remove-source") {
      if (argument == "") {
        println("Использование: remove-source <относительный путь>")
        (session, config)
      } else {
        val filtered = session.sources.filterNot(_.relativePath == argument)
        if (filtered.size == session.sources.size) {
          println("Не найдено: " + argument)
          (session, config)
        } else {
          println("Исключён из набора: " + argument)
          Logger.log("Исключён исходный объект " + argument)
          (session.copy(sources = filtered, plan = None), config)
        }
      }

    } else if (command == "sources") {
      if (session.sources.isEmpty) println("Набор пуст")
      else println(describeSources(session.sources))
      (session, config)

    } else if (command == "add-media") {
      if (argument == "") {
        println("Использование: add-media <путь к каталогу носителя>")
        (session, config)
      } else {
        val dir = new File(argument)
        if (!dir.isDirectory) {
          println("Каталог недоступен: " + argument)
          (session, config)
        } else if (!dir.canWrite) {
          println("Носитель защищён от записи: " + argument)
          (session, config)
        } else {
          val entered = Utils.prompt("  Название носителя")
          val num = session.media.size + 1
          var name = "MEDIA-" + num
          if (entered != "") name = entered
          val media = Media(num, name, dir.getAbsolutePath, dir.getUsableSpace,
            config.reservedSpacePerMedia, Long.MaxValue)
          println("Носитель " + media.number + ": " + media.name)
          println("  Доступно физически: " + Utils.formatSize(media.totalSpace))
          println("  Резерв: " + Utils.formatSize(media.reservedSpace))
          println("  Разрешено использовать: " + Utils.formatSize(media.availableSpace))
          Logger.log("Добавлен носитель " + media.name + ": " + media.path)
          (session.copy(media = session.media :+ media, plan = None), config)
        }
      }

    } else if (command == "limit-media") {
      val tokens = argument.split("\\s+").filter(_.nonEmpty)
      if (tokens.length != 2) {
        println("Использование: limit-media <номер> <объём, например 700MB>")
        (session, config)
      } else {
        var num = -1
        var limit = -1L
        try { num = tokens(0).toInt } catch { case _: Exception => num = -1 }
        try { limit = Config.parseSize(tokens(1)) } catch { case _: Exception => limit = -1L }
        if (num < 0) {
          println("Неверный номер носителя: " + tokens(0))
          (session, config)
        } else if (limit < 0) {
          println("Не удалось разобрать объём: " + tokens(1))
          (session, config)
        } else {
          var exists = false
          for (m <- session.media) if (m.number == num) exists = true
          if (!exists) {
            println("Носитель " + num + " не найден")
            (session, config)
          } else {
            val updated = session.media.map(m =>
              if (m.number == num) m.copy(limitSpace = limit) else m)
            println("Для носителя " + num + " задан лимит: " + Utils.formatSize(limit))
            (session.copy(media = updated, plan = None), config)
          }
        }
      }

    } else if (command == "remove-media") {
      var num = -1
      try { num = argument.toInt } catch { case _: Exception => num = -1 }
      if (session.media.isEmpty) {
        println("Носители не добавлены")
        (session, config)
      } else if (num < 0) {
        println("Неверный номер: " + argument)
        (session, config)
      } else {
        val filtered = session.media.filterNot(_.number == num)
        if (filtered.size == session.media.size) {
          println("Носитель " + num + " не найден")
          (session, config)
        } else {
          var i = 1
          val renumbered = filtered.map { m =>
            val r = m.copy(number = i)
            i += 1
            r
          }
          println("Носитель " + num + " удалён из списка")
          (session.copy(media = renumbered, plan = None), config)
        }
      }

    } else if (command == "media") {
      if (session.media.isEmpty) println("Носители не добавлены")
      else {
        println()
        println("Носители:")
        println()
        for (m <- session.media) {
          println(m.number + ". " + m.name)
          println("   Путь: " + m.path)
          println("   Доступно: " + Utils.formatSize(m.availableSpace))
        }
      }
      (session, config)

    } else if (command == "plan") {
      if (session.setName.isEmpty) {
        println("Сначала создайте набор: create-set <имя>")
        (session, config)
      } else if (session.media.isEmpty) {
        println("Добавьте хотя бы один носитель: add-media <путь>")
        (session, config)
      } else {
        val name = session.setName.get
        val unreadable = Sources.unreadable(session.sources)
        val conflicts = Sources.pathConflicts(session.sources)

        if (conflicts.nonEmpty) {
          println(describeProblems(unreadable, conflicts))
          println()
          println("Конфликты путей нужно устранить вручную: remove-source <путь>")
          (session, config)
        } else if (unreadable.nonEmpty) {
          println(describeProblems(unreadable, conflicts))
          val answer = askResolve()
          if (answer == "1") {
            val paths = unreadable.map(_.relativePath).toSet
            val filtered = session.sources.filterNot(sf => paths.contains(sf.relativePath))
            println("Исключено файлов: " + unreadable.size)
            (session.copy(sources = filtered, plan = None), config)
          } else if (answer == "2") {
            println("Повторите команду plan после устранения проблем")
            (session, config)
          } else {
            println("Формирование набора отменено")
            (session.copy(sources = Nil, plan = None), config)
          }
        } else {
          Planner.build(name, session.sources, session.media, config) match {
            case Left(err) =>
              println()
              println(err)
              (session, config)
            case Right(plan) =>
              println(Planner.describe(plan))
              println()
              println("Частей: " + plan.parts.size + ", суммарный объём: " +
                Utils.formatSize(plan.totalSize))
              println("Для записи введите write")
              Logger.log("Построен план набора " + name + ": частей " + plan.parts.size)
              (session.copy(plan = Some(plan)), config)
          }
        }
      }

    } else if (command == "write") {
      if (session.plan.isEmpty) {
        println("Сначала постройте план: plan")
        (session, config)
      } else {
        val plan = session.plan.get
        var missing = 0
        for (sf <- session.sources) {
          if (!new File(sf.absolutePath).exists()) missing += 1
        }
        if (missing > 0) {
          println("Исходные файлы изменились: недоступно " + missing +
            ". Перестройте план командой plan")
          (session.copy(plan = None), config)
        } else if (!Utils.askYesNo("Начать запись")) {
          println("Запись отменена")
          (session, config)
        } else {
          Writer.write(plan, session.sources, session.emptyDirs, config) match {
            case Left(err) =>
              println()
              println(err)
              (session, config)
            case Right(manifest) =>
              val path = plan.mediaList.head.path + "/" + config.manifestFile
              (session.copy(lastManifest = Some(path)), config)
          }
        }
      }

    } else if (command == "resume") {
      val statePath = config.workDirectory + "/state.txt"
      val loaded = ManifestIO.load(statePath)
      if (loaded.isLeft) {
        println("Нет сохранённого состояния: " + loaded.left.get)
        (session, config)
      } else {
        val state = loaded.right.get
        if (state.completed) {
          println("Набор уже завершён")
          (session, config)
        } else {
          println()
          println("Обнаружена незавершённая операция:")
          println("  Набор: " + state.name)
          println("  Завершено частей: " + state.partsWritten + " из " + state.parts.size)
          if (Utils.askYesNo("Продолжить запись")) {
            Writer.resume(state, config) match {
              case Left(err) =>
                println()
                println(err)
              case Right(m) =>
                println()
                println("Запись завершена: " + m.partsWritten + " частей")
            }
          }
          (session, config)
        }
      }

    } else if (command == "verify") {
      var path = argument
      if (path == "") path = Utils.prompt("  Путь к манифесту")
      val loaded = ManifestIO.load(path)
      if (loaded.isLeft) {
        println("Ошибка: " + loaded.left.get)
      } else {
        Verifier.run(loaded.right.get, config) match {
          case Left(err) =>
            println()
            println(err)
          case Right(_) =>
            println()
            println("Проверка набора пройдена успешно")
        }
      }
      (session, config)

    } else if (command == "restore") {
      val manifestPath = Utils.prompt("  Путь к манифесту")
      var output = argument
      if (output == "") output = Utils.prompt("  Каталог восстановления")
      val loaded = ManifestIO.load(manifestPath)
      if (loaded.isLeft) {
        println("Ошибка: " + loaded.left.get)
      } else {
        Restorer.run(loaded.right.get, output, config) match {
          case Left(err) =>
            println()
            println(err)
          case Right(msg) =>
            println()
            println(msg)
        }
      }
      (session, config)

    } else if (command == "manifest") {
      if (argument == "") {
        println("Использование: manifest <путь к файлу манифеста>")
      } else {
        val loaded = ManifestIO.load(argument)
        if (loaded.isLeft) println("Ошибка: " + loaded.left.get)
        else println(describeManifest(loaded.right.get))
      }
      (session, config)

    } else if (command == "reload") {
      val loaded = Config.load(configPath)
      if (loaded.isLeft) {
        println("Не удалось перезагрузить конфигурацию: " + loaded.left.get)
        (session, config)
      } else {
        val checked = Config.validate(loaded.right.get)
        if (checked.isLeft) {
          println("Не удалось перезагрузить конфигурацию: " + checked.left.get)
          (session, config)
        } else {
          Logger.init(checked.right.get.logFile)
          Logger.log("Конфигурация перезагружена")
          println("Конфигурация перезагружена из " + configPath)
          (session, checked.right.get)
        }
      }

    } else if (command == "exit" || command == "quit") {
      println("Завершение работы")
      null

    } else {
      println("Неизвестная команда: " + command)
      Logger.log("Неизвестная команда: " + command)
      (session, config)
    }
  }

  private def describeSources(files: List[SourceFile]): String = {
    val total = files.map(_.size).sum
    val sorted = files.sortBy(_.relativePath)
    val sb = new StringBuilder
    sb.append("Набор: всего файлов ").append(files.size).append("\n")
    sb.append("Общий объём: ").append(Utils.formatSize(total)).append("\n\n")
    sorted.take(20).foreach { sf =>
      sb.append("  ").append(sf.relativePath).append("  ")
        .append(Utils.formatSize(sf.size)).append("\n")
    }
    if (sorted.size > 20) {
      sb.append("  ... и ещё ").append(sorted.size - 20).append("\n")
    }
    sb.toString
  }

  private def describeProblems(unreadable: List[SourceFile], conflicts: List[String]): String = {
    val sb = new StringBuilder
    sb.append("\nОбнаружены проблемы перед построением плана:\n")
    if (unreadable.nonEmpty) {
      sb.append("\nНедоступно для чтения: ").append(unreadable.size).append("\n")
      unreadable.take(10).foreach { u =>
        sb.append("  ").append(u.relativePath).append("\n")
      }
    }
    if (conflicts.nonEmpty) {
      sb.append("\nКонфликтов путей: ").append(conflicts.size).append("\n")
      conflicts.take(10).foreach { c =>
        sb.append("  ").append(c).append("\n")
      }
    }
    sb.toString
  }

  private def askResolve(): String = {
    println()
    println("Выберите действие:")
    println("  1 - исключить недоступные файлы из набора")
    println("  2 - повторить проверку")
    println("  3 - отменить формирование набора")
    Utils.prompt("  Действие")
  }

  private def describeManifest(m: Manifest): String = {
    val sb = new StringBuilder
    sb.append("\nНабор: ").append(m.name).append("\n")
    sb.append("Идентификатор: ").append(m.setId).append("\n")
    sb.append("Создан: ").append(m.createdAt).append("\n")
    sb.append("Носителей: ").append(m.mediaCount)
      .append(" (").append(m.mediaNames.mkString(", ")).append(")\n")
    sb.append("Частей: ").append(m.parts.size)
      .append(", записано: ").append(m.partsWritten).append("\n")
    sb.append("Исходных файлов: ").append(m.sourceFiles.size).append("\n")
    val total = m.sourceFiles.map(_.size).sum
    sb.append("Исходный объём: ").append(Utils.formatSize(total)).append("\n")
    sb.append("Завершён: ").append(if (m.completed) "да" else "нет").append("\n")
    sb.append("\nРаспределение частей:\n")
    for (p <- m.parts.sortBy(_.number)) {
      sb.append("  ").append(p.fileName).append("  носитель ")
        .append(p.mediaNumber).append("  ").append(Utils.formatSize(p.size)).append("\n")
    }
    sb.toString
  }

  private def printHelp(): Unit = {
    println()
    println("Команды:")
    println("  create-set <имя>            создать новый переносимый набор")
    println("  add-file <путь>             добавить отдельный файл")
    println("  add-directory <путь>        добавить каталог со всем содержимым")
    println("  remove-source <путь>        исключить объект из набора")
    println("  sources                     показать состав набора")
    println("  add-media <путь>            добавить носитель")
    println("  limit-media <номер> <объём> ограничить используемый объём носителя")
    println("  remove-media <номер>        удалить носитель из списка")
    println("  media                       показать носители")
    println("  plan                        построить план распределения")
    println("  write                       начать запись")
    println("  resume                      продолжить прерванную запись")
    println("  verify [манифест]           проверить готовый набор")
    println("  restore [каталог]           восстановить файлы")
    println("  manifest <путь>             показать информацию из манифеста")
    println("  reload                      перезагрузить конфигурацию")
    println("  exit                        завершить работу")
  }
}