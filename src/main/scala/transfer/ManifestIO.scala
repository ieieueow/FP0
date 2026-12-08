package transfer

import java.io.{File, OutputStreamWriter, PrintWriter, FileOutputStream}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.io.Source
import scala.collection.mutable

object ManifestIO {

  private val timeFormat = DateTimeFormatter.ISO_LOCAL_DATE_TIME

  private def parseLines(path: String): List[String] = {
    val source = Source.fromFile(path, "UTF-8")
    val result = source.getLines().map(_.trim).filter(_.nonEmpty).toList
    source.close()
    result
  }

  def save(manifest: Manifest, path: String): Either[String, Unit] = {
    try {
      val file = new File(path)
      if (file.getParentFile != null) file.getParentFile.mkdirs()

      val out = new PrintWriter(new OutputStreamWriter(new FileOutputStream(file), "UTF-8"))
      out.println("format=transfer-manifest-1")
      out.println("setId=" + manifest.setId)
      out.println("name=" + manifest.name)
      out.println("createdAt=" + manifest.createdAt.format(timeFormat))
      out.println("mediaCount=" + manifest.mediaCount)
      out.println("mediaNames=" + manifest.mediaNames.mkString(";"))
      out.println("completed=" + manifest.completed)
      out.println("partsWritten=" + manifest.partsWritten)

      for (d <- manifest.emptyDirs) out.println("emptyDir=" + d)

      for (sf <- manifest.sourceFiles.sortBy(_.offset)) {
        out.println("[file]")
        out.println("relativePath=" + sf.relativePath)
        out.println("size=" + sf.size)
        out.println("offset=" + sf.offset)
        out.println("checksum=" + sf.checksum)
        out.println("lastModified=" + sf.lastModified)
      }

      for (p <- manifest.parts.sortBy(_.number)) {
        out.println("[part]")
        out.println("number=" + p.number)
        out.println("fileName=" + p.fileName)
        out.println("mediaNumber=" + p.mediaNumber)
        out.println("size=" + p.size)
        out.println("checksum=" + p.checksum)
      }
      out.close()
      Right(())
    } catch {
      case e: Exception => Left("Не удалось сохранить манифест: " + e.getMessage)
    }
  }

  def load(path: String): Either[String, Manifest] = {
    val file = new File(path)
    if (!file.exists()) Left("Манифест не найден: " + path)
    else try {
      val lines = parseLines(path)

      val params = mutable.HashMap[String, String]()
      val files = mutable.ListBuffer.empty[Map[String, String]]
      val parts = mutable.ListBuffer.empty[Map[String, String]]
      val emptyDirs = mutable.ListBuffer.empty[String]

      var buffer = mutable.HashMap[String, String]()
      var section = ""

      def flush(): Unit = {
        if (buffer.nonEmpty) {
          if (section == "file") files += buffer.toMap
          else if (section == "part") parts += buffer.toMap
          buffer = mutable.HashMap[String, String]()
        }
      }

      for (line <- lines) {
        if (line == "[file]") {
          flush()
          section = "file"
        } else if (line == "[part]") {
          flush()
          section = "part"
        } else {
          val idx = line.indexOf('=')
          if (idx > 0) {
            val k = line.substring(0, idx)
            val v = line.substring(idx + 1)
            if (section == "") {
              if (k == "emptyDir") emptyDirs += v
              else params += (k -> v)
            } else {
              buffer += (k -> v)
            }
          }
        }
      }
      flush()

      val sourceFiles = files.toList.map { m =>
        SourceFile(
          m.getOrElse("relativePath", ""),
          "",
          m.getOrElse("size", "0").toLong,
          m.getOrElse("offset", "0").toLong,
          m.getOrElse("checksum", ""),
          m.getOrElse("lastModified", "0").toLong
        )
      }

      val partList = parts.toList.map { m =>
        Part(
          m.getOrElse("number", "0").toInt,
          m.getOrElse("fileName", ""),
          m.getOrElse("mediaNumber", "0").toInt,
          m.getOrElse("size", "0").toLong,
          m.getOrElse("checksum", "")
        )
      }

      var createdAt = LocalDateTime.now()
      try {
        createdAt = LocalDateTime.parse(params.getOrElse("createdAt", ""), timeFormat)
      } catch {
        case _: Exception => createdAt = LocalDateTime.now()
      }

      var mediaNames = List[String]()
      if (params.contains("mediaNames") && params("mediaNames") != "") {
        mediaNames = params("mediaNames").split(";").toList
      }

      Right(Manifest(
        params.getOrElse("setId", "unknown"),
        params.getOrElse("name", "unknown"),
        createdAt,
        params.getOrElse("mediaCount", "0").toInt,
        mediaNames,
        partList,
        sourceFiles,
        emptyDirs.toList,
        params.getOrElse("completed", "false").toBoolean,
        params.getOrElse("partsWritten", "0").toInt
      ))
    } catch {
      case e: Exception => Left("Манифест повреждён: " + e.getMessage)
    }
  }

  def saveMediaInfo(setId: String, setName: String, media: Media, totalMedia: Int,
                    partNumbers: List[Int], completed: Boolean,
                    config: Config, mediaPath: String): Either[String, Unit] = {
    try {
      val file = new File(new File(mediaPath), config.mediaDescriptorFile)
      val out = new PrintWriter(new OutputStreamWriter(new FileOutputStream(file), "UTF-8"))
      out.println("format=transfer-media-1")
      out.println("setId=" + setId)
      out.println("setName=" + setName)
      out.println("mediaNumber=" + media.number)
      out.println("mediaName=" + media.name)
      out.println("totalMedia=" + totalMedia)
      out.println("parts=" + partNumbers.sorted.mkString(","))
      out.println("writeCompleted=" + completed)
      out.close()
      Right(())
    } catch {
      case e: Exception => Left("Не удалось записать описание носителя: " + e.getMessage)
    }
  }

  def loadMediaInfo(mediaPath: String, config: Config): Option[Map[String, String]] = {
    val file = new File(new File(mediaPath), config.mediaDescriptorFile)
    if (!file.exists()) None
    else try {
      val lines = parseLines(file.getPath)
      val result = mutable.HashMap[String, String]()
      for (line <- lines) {
        val idx = line.indexOf('=')
        if (idx > 0) result(line.substring(0, idx)) = line.substring(idx + 1)
      }
      Some(result.toMap)
    } catch {
      case _: Exception => None
    }
  }
}