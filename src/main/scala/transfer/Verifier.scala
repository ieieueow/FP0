package transfer

import java.io.File

object Verifier {

  case class PartCheck(part: Part, status: String)

  def run(manifest: Manifest, config: Config): Either[String, List[PartCheck]] = {
    if (!manifest.completed) Left("Набор не был завершён: манифест помечен как незавершённый")
    else {
      println("\nПроверка набора " + manifest.name)
      println("Частей: " + manifest.parts.size)
      println("Носителей: " + manifest.mediaCount + "\n")

      val results = scala.collection.mutable.ListBuffer.empty[PartCheck]
      val extraParts = scala.collection.mutable.ListBuffer.empty[String]

      var mediaNumber = 1
      while (mediaNumber <= manifest.mediaCount) {
        var name = "носитель " + mediaNumber
        if (mediaNumber - 1 < manifest.mediaNames.size) name = manifest.mediaNames(mediaNumber - 1)
        println("Носитель " + mediaNumber + " из " + manifest.mediaCount + ": " + name)
        val path = Utils.prompt("  Путь к носителю")
        val dir = new File(path)

        if (!dir.isDirectory) {
          println("  Носитель недоступен")
          for (p <- manifest.parts.filter(_.mediaNumber == mediaNumber))
            results += PartCheck(p, "носитель недоступен: " + path)
        } else {
          val info = ManifestIO.loadMediaInfo(path, config)
          if (info.isDefined) {
            val m = info.get
            val setId = m.getOrElse("setId", "")
            var num = 0
            try { num = m.getOrElse("mediaNumber", "0").toInt } catch { case _: Exception => }
            if (setId != manifest.setId) println("  Носитель из другого набора (" + setId + ")")
            else if (num != mediaNumber) println("  Неверный номер носителя: " + num)
            else println("  Описание носителя соответствует набору")
          } else println("  Описание носителя не найдено, проверяем только части")

          for (part <- manifest.parts.filter(_.mediaNumber == mediaNumber).sortBy(_.number)) {
            val file = new File(dir, part.fileName)
            var status = ""
            if (!file.exists()) status = "часть отсутствует"
            else if (file.length() != part.size)
              status = "неверный размер: " + file.length() + ", ожидался " + part.size
            else {
              val actual = Utils.sha256(file)
              if (actual != part.checksum) status = "контрольная сумма не совпадает"
              else status = "успешно"
            }
            results += PartCheck(part, status)
            println("  " + part.fileName + ": " + status)
          }

          val expected = manifest.parts.filter(_.mediaNumber == mediaNumber)
            .map(_.fileName).toSet
          val present = scala.collection.mutable.HashSet[String]()
          val list = dir.listFiles()
          if (list != null) {
            for (f <- list) {
              if (f.isFile && f.getName.contains(".part")) present += f.getName
            }
          }
          val extra = present -- expected
          if (extra.nonEmpty) {
            println("  Лишние части: " + extra.mkString(", "))
            for (e <- extra) extraParts += ("носитель " + mediaNumber + ": " + e)
          }
        }
        mediaNumber += 1
      }

      val broken = results.filter(_.status != "успешно").toList
      if (broken.isEmpty && extraParts.isEmpty) Right(results.toList)
      else {
        val sb = new StringBuilder
        sb.append("Восстановление полного набора невозможно.\n\n")
        for (pc <- broken) {
          sb.append("Повреждена часть: ").append(pc.part.fileName).append("\n")
          sb.append("Носитель: ").append(pc.part.mediaNumber).append("\n")
          sb.append("Ожидаемый размер: ").append(pc.part.size).append("\n")
          sb.append("Ожидаемая контрольная сумма: ").append(pc.part.checksum).append("\n")
          sb.append("Причина: ").append(pc.status).append("\n\n")
        }
        if (extraParts.nonEmpty) {
          sb.append("Лишние части:\n")
          for (e <- extraParts) sb.append(e).append("\n")
        }
        Left(sb.toString)
      }
    }
  }
}