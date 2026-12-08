package transfer

object Planner {

  private def fsLimit(config: Config): Long = {
    if (config.maxPartSizeOnMedia > 0) config.maxPartSizeOnMedia
    else Long.MaxValue
  }

  private def partSizeFor(media: Media, config: Config, remaining: Long): Long = {
    val byMedia = media.availableSpace
    var size = config.defaultPartSize
    if (fsLimit(config) < size) size = fsLimit(config)
    if (byMedia < size) size = byMedia
    if (remaining < size) size = remaining
    size
  }

  def build(setName: String, files: List[SourceFile], media: List[Media],
            config: Config): Either[String, Plan] = {
    if (files.isEmpty) Left("В наборе нет исходных данных")
    else if (media.isEmpty) Left("Не подключено ни одного носителя")
    else {
      val total = files.map(_.size).sum
      val allowed = media.map(_.availableSpace).sum

      if (total > allowed) {
        val sb = new StringBuilder
        sb.append("Недостаточно места для создания набора.\n\n")
        sb.append("Требуется: ").append(Utils.formatSize(total)).append("\n")
        sb.append("Доступно с учётом резерва: ").append(Utils.formatSize(allowed)).append("\n")
        sb.append("Не хватает: ").append(Utils.formatSize(total - allowed)).append("\n\n")
        sb.append("Добавьте ещё один носитель или измените состав исходных данных.")
        Left(sb.toString)
      } else {
        val tooSmall = media.filter(m => partSizeFor(m, config, Long.MaxValue) < config.minimumPartSize)
        if (tooSmall.nonEmpty) {
          val names = tooSmall.map(_.name).mkString(", ")
          Left("Носитель не способен вместить даже одну часть: " + names + "\n" +
            "Минимальный размер части: " + Utils.formatSize(config.minimumPartSize))
        } else if (fsLimit(config) < config.minimumPartSize) {
          Left("Лимит файловой системы (" + Utils.formatSize(fsLimit(config)) + ") меньше " +
            "минимального размера части (" + Utils.formatSize(config.minimumPartSize) + ")")
        } else {
          val parts = distribute(setName, total, media, config)
          Right(Plan(setName, total, parts, media))
        }
      }
    }
  }

  private def distribute(setName: String, total: Long, media: List[Media],
                         config: Config): List[Part] = {
    var remaining = total
    var mediaIdx = 0
    var partNumber = 1
    val parts = scala.collection.mutable.ListBuffer[Part]()

    while (remaining > 0 && mediaIdx < media.length) {
      val mediaItem = media(mediaIdx)
      val used = parts.filter(_.mediaNumber == mediaItem.number).map(_.size).sum
      val free = mediaItem.availableSpace - used

      var size = config.defaultPartSize
      if (fsLimit(config) < size) size = fsLimit(config)
      if (free < size) size = free
      if (remaining < size) size = remaining

      if (size <= 0) mediaIdx += 1
      else if (size < config.minimumPartSize && size < remaining) mediaIdx += 1
      else {
        val fileName = nameFor(config.fileNameTemplate, setName, partNumber)
        parts += Part(partNumber, fileName, mediaItem.number, size, "")
        remaining -= size
        partNumber += 1
      }
    }

    parts.toList
  }

  def nameFor(template: String, setName: String, number: Int): String = {
    var result = template.replace("{setName}", setName)
    val numStr =
      if (number < 10) "00" + number
      else if (number < 100) "0" + number
      else "" + number
    result = result.replace("{number}", numStr)
    result
  }

  def describe(plan: Plan): String = {
    val sb = new StringBuilder
    sb.append("\nПлан набора ").append(plan.setName).append("\n\n")
    sb.append("Исходный объём: ").append(Utils.formatSize(plan.totalSize)).append("\n")
    sb.append("Носителей: ").append(plan.mediaList.size).append("\n")
    sb.append("Частей: ").append(plan.parts.size).append("\n")

    for (mediaItem <- plan.mediaList) {
      val onMedia = plan.parts.filter(_.mediaNumber == mediaItem.number)
      if (onMedia.nonEmpty) {
        val numbers = onMedia.map(_.number)
        val occupied = onMedia.map(_.size).sum
        val range =
          if (numbers.size == 1) numbers.head.toString
          else numbers.head + "–" + numbers.last
        sb.append("\nНоситель ").append(mediaItem.number).append(": ")
          .append(mediaItem.name).append("\n")
        sb.append("Части: ").append(range).append("\n")
        sb.append("Будет записано: ").append(Utils.formatSize(occupied)).append("\n")
        sb.append("Останется: ")
          .append(Utils.formatSize(mediaItem.availableSpace - occupied)).append("\n")
      }
    }
    sb.toString
  }
}