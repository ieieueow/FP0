package transfer

import java.io.{BufferedInputStream, BufferedOutputStream, File, FileInputStream, FileOutputStream}
import scala.collection.mutable

object Restorer {

  def run(manifest: Manifest, outputDir: String, config: Config): Either[String, String] = {
    if (!manifest.completed) Left("Набор не завершён: восстановление невозможно")
    else {
      val totalNeeded = manifest.sourceFiles.map(_.size).sum

      val outDir = new File(outputDir)
      var free = new File(".").getUsableSpace
      if (outDir.exists()) free = outDir.getUsableSpace

      println("\nНабор: " + manifest.name)
      println("Носителей: " + manifest.mediaCount)
      println("Частей: " + manifest.parts.size)
      println("Исходных файлов: " + manifest.sourceFiles.size)
      println("Исходный объём: " + Utils.formatSize(totalNeeded))
      println("Каталог восстановления: " + outDir.getAbsolutePath)

      if (free < totalNeeded) {
        Left("Недостаточно места для восстановления: нужно " +
          Utils.formatSize(totalNeeded) + ", свободно " + Utils.formatSize(free))
      } else {
        val partsRes = collectParts(manifest, config)
        if (partsRes.isLeft) Left(partsRes.left.get)
        else {
          outDir.mkdirs()
          extract(manifest, partsRes.right.get, outDir, config)
        }
      }
    }
  }

  private def collectParts(manifest: Manifest, config: Config): Either[String, Map[Int, File]] = {
    val result = mutable.HashMap.empty[Int, File]
    var failure: String = null
    var mediaNumber = 1

    while (mediaNumber <= manifest.mediaCount && failure == null) {
      var name = "носитель " + mediaNumber
      if (mediaNumber - 1 < manifest.mediaNames.size) name = manifest.mediaNames(mediaNumber - 1)

      println("\nНоситель " + mediaNumber + " из " + manifest.mediaCount + ": " + name)
      val path = Utils.prompt("  Путь к носителю")
      val dir = new File(path)

      if (!dir.isDirectory) {
        failure = "Носитель " + mediaNumber + " недоступен: " + path
      } else {
        val info = ManifestIO.loadMediaInfo(path, config)
        if (info.isDefined) {
          val m = info.get
          val setId = m.getOrElse("setId", "")
          var num = 0
          try { num = m.getOrElse("mediaNumber", "0").toInt }
          catch { case _: Exception => num = 0 }

          if (setId != manifest.setId) failure = "Носитель " + mediaNumber + " из другого набора (" + setId + ")"
          else if (num != mediaNumber) failure = "Неверный номер носителя: " + num + ", ожидался " + mediaNumber
        }

        if (failure == null) {
          val onMedia = manifest.parts.filter(_.mediaNumber == mediaNumber).sortBy(_.number)
          var i = 0
          while (i < onMedia.size && failure == null) {
            val part = onMedia(i)
            val file = new File(dir, part.fileName)

            if (!file.exists()) failure = "Часть " + part.fileName + " отсутствует на носителе " + mediaNumber
            else {
              val actual = Utils.sha256(file)
              if (actual != part.checksum) {
                failure = "Часть " + part.fileName + " повреждена. Ожидалось " +
                  part.checksum + ", получено " + actual
              } else result(part.number) = file
            }
            i += 1
          }
          if (failure == null) println("  Все части носителя прочитаны и проверены")
        }
      }
      mediaNumber += 1
    }

    if (failure != null) Left(failure)
    else Right(result.toMap)
  }

  private def resolveTarget(target: File, mode: String): Either[String, File] = {
    if (!target.exists()) Right(target)
    else if (mode == "forbid") Left("Файл уже существует: " + target.getPath)
    else if (mode == "overwrite") Right(target)
    else if (mode == "rename") {
      var i = 1
      var candidate = new File(target.getParentFile, target.getName + "." + i)
      while (candidate.exists()) {
        i += 1
        candidate = new File(target.getParentFile, target.getName + "." + i)
      }
      Right(candidate)
    } else if (mode == "ask") {
      if (Utils.askYesNo("Перезаписать " + target.getPath)) Right(target)
      else Left("Восстановление отменено пользователем")
    } else Left("Неизвестный режим перезаписи: " + mode)
  }

  private def extract(manifest: Manifest, parts: Map[Int, File], outDir: File, config: Config): Either[String, String] = {
    val ordered = manifest.parts.sortBy(_.number)
    if (ordered.isEmpty) return Left("В манифесте нет частей")

    println("\nВосстановление файлов...")

    var partIndex = 0
    var in: BufferedInputStream = null
    var failure: String = null

    def closeCurrent(): Unit = {
      if (in != null) in.close()
      in = null
    }

    def nextPart(): Boolean = {
      closeCurrent()
      if (partIndex >= ordered.size) false
      else {
        in = new BufferedInputStream(new FileInputStream(parts(ordered(partIndex).number)))
        true
      }
    }

    def readInto(out: BufferedOutputStream, count: Long): Either[String, Unit] = {
      val buffer = new Array[Byte](8192)
      var done = 0L
      var error: String = null

      while (done < count && error == null) {
        if (in == null && !nextPart()) error = "Данные в частях закончились раньше, чем восстановлены файлы"

        if (error == null) {
          val want = math.min(buffer.length.toLong, count - done).toInt
          val n = in.read(buffer, 0, want)
          if (n < 0) {
            partIndex += 1
            if (!nextPart()) error = "Данные в частях закончились раньше, чем восстановлены файлы"
          } else {
            out.write(buffer, 0, n)
            done += n
          }
        }
      }

      if (error != null) Left(error) else Right(())
    }

    try {
      val sorted = manifest.sourceFiles.sortBy(_.offset)
      var fileIndex = 0
      var writtenFiles = 0

      while (fileIndex < sorted.size && failure == null) {
        val sf = sorted(fileIndex)
        val original = new File(outDir, sf.relativePath)

        if (original.getParentFile != null) original.getParentFile.mkdirs()

        val target = resolveTarget(original, config.overwriteMode)
        if (target.isLeft) failure = target.left.get
        else {
          val out = new BufferedOutputStream(new FileOutputStream(target.right.get))
          try {
            val r = readInto(out, sf.size)
            if (r.isLeft) failure = r.left.get
            else {
              writtenFiles += 1
              if (sf.lastModified > 0) target.right.get.setLastModified(sf.lastModified)
            }
          } finally {
            out.close()
          }
        }
        fileIndex += 1
      }

      if (failure == null) {
        for (d <- manifest.emptyDirs) {
          val dir = new File(outDir, d)
          if (!dir.exists()) dir.mkdirs()
        }
      }

      if (failure != null) Left(failure)
      else {
        val broken = mutable.ListBuffer[String]()
        for (sf <- manifest.sourceFiles) {
          val target = new File(outDir, sf.relativePath)
          if (!target.exists() || Utils.sha256(target) != sf.checksum) broken += sf.relativePath
        }

        if (broken.nonEmpty) {
          Left("Восстановление завершено с ошибками.\nФайлов восстановлено: " +
            writtenFiles + "\nНе прошли проверку: " + broken.mkString(", "))
        } else {
          Logger.log("Восстановление набора " + manifest.name + ": файлов " + writtenFiles)
          Right("Восстановление завершено.\nКаталог: " + outDir.getAbsolutePath +
            "\nФайлов восстановлено: " + writtenFiles +
            "\nВсе файлы прошли проверку контрольных сумм")
        }
      }
    } catch {
      case e: Exception => Left("Ошибка восстановления: " + e.getMessage)
    } finally {
      closeCurrent()
    }
  }
}