package transfer

import java.io.File
import scala.io.Source

case class Config(
                   workDirectory: String,
                   logFile: String,
                   defaultPartSize: Long,
                   minimumPartSize: Long,
                   maxPartSizeOnMedia: Long,
                   reservedSpacePerMedia: Long,
                   verifyAfterWrite: Boolean,
                   checksumAlgorithm: String,
                   overwriteMode: String,
                   preserveEmptyDirectories: Boolean,
                   fileNameTemplate: String,
                   manifestFile: String,
                   mediaDescriptorFile: String,
                   archiveEnabled: Boolean,
                   archiveCommand: String,
                   archiveFormat: String,
                   compressionLevel: Int
                 )

object Config {

  val defaults = Config(
    "transfer-work", "transfer.log",
    2L * 1024 * 1024 * 1024,
    64L * 1024 * 1024,
    4L * 1024 * 1024 * 1024,
    500L * 1024 * 1024,
    true, "SHA-256", "ask", true,
    "{setName}.part{number}", "manifest.txt", "media-info.txt",
    false, "7z", "7z", 0
  )

  def load(path: String): Either[String, Config] = {
    val file = new File(path)
    if (!file.exists()) Left("Файл конфигурации не найден: " + path)
    else try {
      val src = Source.fromFile(file, "UTF-8")
      val lines = src.getLines().map(_.trim)
        .filter(l => l.nonEmpty && !l.startsWith("#")).toList
      src.close()

      val params = lines.flatMap { line =>
        val idx = line.indexOf('=')
        if (idx > 0) Some(line.substring(0, idx).trim -> line.substring(idx + 1).trim)
        else None
      }.toMap

      def get(key: String): String = params.getOrElse(key, "")

      val cfg = Config(
        if (get("workDirectory") == "") defaults.workDirectory else get("workDirectory"),
        if (get("logFile") == "") defaults.logFile else get("logFile"),
        if (get("defaultPartSize") == "") defaults.defaultPartSize else parseSize(get("defaultPartSize")),
        if (get("minimumPartSize") == "") defaults.minimumPartSize else parseSize(get("minimumPartSize")),
        if (get("maxPartSizeOnMedia") == "") defaults.maxPartSizeOnMedia else parseSize(get("maxPartSizeOnMedia")),
        if (get("reservedSpacePerMedia") == "") defaults.reservedSpacePerMedia else parseSize(get("reservedSpacePerMedia")),
        if (get("verifyAfterWrite") == "") defaults.verifyAfterWrite else get("verifyAfterWrite").toBoolean,
        if (get("checksumAlgorithm") == "") defaults.checksumAlgorithm else get("checksumAlgorithm"),
        if (get("overwriteMode") == "") defaults.overwriteMode else get("overwriteMode"),
        if (get("preserveEmptyDirectories") == "") defaults.preserveEmptyDirectories else get("preserveEmptyDirectories").toBoolean,
        if (get("fileNameTemplate") == "") defaults.fileNameTemplate else get("fileNameTemplate"),
        if (get("manifestFile") == "") defaults.manifestFile else get("manifestFile"),
        if (get("mediaDescriptorFile") == "") defaults.mediaDescriptorFile else get("mediaDescriptorFile"),
        if (get("archiveEnabled") == "") defaults.archiveEnabled else get("archiveEnabled").toBoolean,
        if (get("archiveCommand") == "") defaults.archiveCommand else get("archiveCommand"),
        if (get("archiveFormat") == "") defaults.archiveFormat else get("archiveFormat"),
        if (get("compressionLevel") == "") defaults.compressionLevel else get("compressionLevel").toInt
      )

      Right(cfg)
    } catch {
      case e: Exception => Left("Ошибка чтения конфигурации: " + e.getMessage)
    }
  }

  def validate(cfg: Config): Either[String, Config] = {
    if (cfg.minimumPartSize <= 0) Left("Минимальный размер части должен быть больше нуля")
    else if (cfg.defaultPartSize <= 0) Left("Размер части должен быть больше нуля")
    else if (cfg.minimumPartSize > cfg.defaultPartSize) Left("Минимальный размер части не может превышать максимальный")
    else if (cfg.maxPartSizeOnMedia < 0) Left("Лимит размера части на носителе не может быть отрицательным")
    else if (cfg.maxPartSizeOnMedia > 0 && cfg.minimumPartSize > cfg.maxPartSizeOnMedia) Left("Минимальный размер части превышает лимит файловой системы")
    else if (cfg.maxPartSizeOnMedia > 0 && cfg.defaultPartSize > cfg.maxPartSizeOnMedia) Left("Размер части по умолчанию превышает лимит файловой системы")
    else if (cfg.reservedSpacePerMedia < 0) Left("Резерв места не может быть отрицательным")
    else if (!cfg.fileNameTemplate.contains("{number}")) Left("Шаблон имени части должен содержать {number}")
    else if (cfg.overwriteMode != "ask" && cfg.overwriteMode != "overwrite" &&
      cfg.overwriteMode != "rename" && cfg.overwriteMode != "forbid") Left("Неизвестный режим перезаписи: " + cfg.overwriteMode)
    else if (cfg.archiveEnabled && cfg.archiveCommand.isEmpty) Left("Не задана команда архиватора")
    else if (cfg.archiveEnabled && cfg.archiveFormat != "tar" &&
      cfg.archiveFormat != "zip" && cfg.archiveFormat != "7z") Left("Неподдерживаемый формат архива: " + cfg.archiveFormat)
    else if (cfg.compressionLevel < 0 || cfg.compressionLevel > 9) Left("Уровень сжатия должен быть от 0 до 9")
    else Right(cfg)
  }

  def parseSize(text: String): Long = {
    val t = text.trim.toUpperCase.replace(" ", "")
    var i = 0
    while (i < t.length && (t.charAt(i).isDigit || t.charAt(i) == '.' || t.charAt(i) == ',')) {
      i += 1
    }
    if (i == 0) throw new IllegalArgumentException("не удалось разобрать размер: " + text)
    val numStr = t.substring(0, i).replace(',', '.')
    val unit = t.substring(i)
    val num = numStr.toDouble

    var mult = 1L
    if (unit == "" || unit == "B") mult = 1L
    else if (unit == "KB") mult = 1024L
    else if (unit == "MB") mult = 1024L * 1024
    else if (unit == "GB") mult = 1024L * 1024 * 1024
    else if (unit == "TB") mult = 1024L * 1024 * 1024 * 1024
    else throw new IllegalArgumentException("неизвестная единица измерения: " + unit)

    (num * mult).toLong
  }
}