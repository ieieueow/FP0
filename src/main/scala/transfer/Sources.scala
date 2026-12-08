package transfer

import java.io.File

object Sources {

  def relativePath(of: File, base: File): String = {
    if (of == base) base.getName
    else {
      val basePath = base.toPath.toAbsolutePath.normalize()
      val filePath = of.toPath.toAbsolutePath.normalize()
      val rel = basePath.relativize(filePath).toString.replace('\\', '/')
      if (rel.isEmpty) base.getName else base.getName + "/" + rel
    }
  }

  def addFile(path: String, existing: List[SourceFile]): Either[String, List[SourceFile]] = {
    val file = new File(path)
    if (!file.exists()) Left("Источник не существует: " + path)
    else if (!file.isFile) Left("Ожидался файл, а не каталог: " + path)
    else if (!file.canRead) Left("Файл недоступен для чтения: " + path)
    else {
      val rel = file.getName
      val dup = existing.exists(_.relativePath == rel)
      if (dup) Left("Два объекта дают одинаковый относительный путь: " + rel)
      else {
        val newFile = SourceFile(rel, file.getAbsolutePath, file.length(), 0L, "",
          file.lastModified())
        Right(existing :+ newFile)
      }
    }
  }

  def addDirectory(path: String, existing: List[SourceFile]): Either[String, List[SourceFile]] = {
    val dir = new File(path)
    if (!dir.exists()) Left("Источник не существует: " + path)
    else if (!dir.isDirectory) Left("Ожидался каталог: " + path)
    else {
      val found = collect(dir)
      if (found.isEmpty) Left("В каталоге нет файлов: " + path)
      else {
        val existingPaths = existing.map(_.relativePath).toSet
        val dups = found.map(_.relativePath).filter(existingPaths.contains)
        if (dups.nonEmpty) {
          Left("Два объекта дают одинаковый относительный путь: " +
            dups.sorted.mkString(", "))
        } else Right(existing ++ found)
      }
    }
  }

  def collect(dir: File): List[SourceFile] = {
    val result = scala.collection.mutable.ListBuffer[SourceFile]()

    def walk(f: File): Unit = {
      if (f.isDirectory) {
        val children = f.listFiles()
        if (children != null) {
          val sortedChildren = children.sortBy(_.getName)
          for (c <- sortedChildren) walk(c)
        }
      } else if (f.isFile && f.canRead) {
        result += SourceFile(relativePath(f, dir), f.getAbsolutePath, f.length(), 0L, "",
          f.lastModified())
      }
    }

    walk(dir)
    result.toList
  }

  def emptyDirs(dir: File): List[String] = {
    val result = scala.collection.mutable.ListBuffer[String]()

    def walk(f: File): Unit = {
      if (f.isDirectory) {
        val children = f.listFiles()
        if (children == null || children.isEmpty) result += relativePath(f, dir)
        else for (c <- children) walk(c)
      }
    }

    walk(dir)
    result.toList
  }

  def unreadable(files: List[SourceFile]): List[SourceFile] = {
    files.filter(sf => !new File(sf.absolutePath).canRead)
  }

  def pathConflicts(files: List[SourceFile]): List[String] = {
    val counts = scala.collection.mutable.HashMap[String, Int]()
    for (sf <- files) {
      val cur = counts.getOrElse(sf.relativePath, 0)
      counts(sf.relativePath) = cur + 1
    }
    counts.filter(_._2 > 1).keys.toList.sorted
  }

  def withOffsets(files: List[SourceFile]): List[SourceFile] = {
    val sorted = files.sortBy(_.relativePath)
    val result = scala.collection.mutable.ListBuffer[SourceFile]()
    var offset = 0L
    for (sf <- sorted) {
      result += sf.copy(offset = offset)
      offset += sf.size
    }
    result.toList
  }
}