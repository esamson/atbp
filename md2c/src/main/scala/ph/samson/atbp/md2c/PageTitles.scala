package ph.samson.atbp.md2c

import better.files.File

object PageTitles {
  val ZeroWidthSpace = "\u200B"

  final case class SourcePage(
      source: File,
      relativePath: String,
      logicalTitle: String
  )

  /** Confluence stores titles with leading and trailing whitespace removed.
    * Identity and duplicate detection use that trimmed text. A draft created
    * with the untrimmed source name publishes as the trimmed title and is
    * rejected when a current page already has it.
    */
  def assign(pages: List[SourcePage]): Map[File, String] =
    pages.groupBy(_.logicalTitle.trim).flatMap { (title, group) =>
      if (group.sizeIs <= 1) {
        group.map(page => page.source -> title)
      } else {
        group.sortBy(_.relativePath).zipWithIndex.map { (page, index) =>
          page.source -> (title + (ZeroWidthSpace * index))
        }
      }
    }
}
