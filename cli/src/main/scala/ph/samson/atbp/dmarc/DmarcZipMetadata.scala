package ph.samson.atbp.dmarc

import java.io.RandomAccessFile
import java.nio.ByteBuffer
import java.nio.ByteOrder.LITTLE_ENDIAN
import java.nio.file.Files
import java.nio.file.LinkOption.NOFOLLOW_LINKS
import java.nio.file.Path
import java.nio.file.attribute.BasicFileAttributes
import java.util.zip.ZipException
import scala.util.Using

private[dmarc] object DmarcZipMetadata {
  private val EndSize = 22
  private val MaxCommentSize = 65535
  // ZipFile scans overlapping 128-byte blocks and can accept padding after the comment.
  private val FooterWindow = EndSize + MaxCommentSize + 128
  private val EndSignature = 0x06054b50
  private val CentralSignature = 0x02014b50
  private val LocalSignature = 0x04034b50
  private val Zip64LocatorSignature = 0x07064b50
  private val Zip64EndSignature = 0x06064b50
  private val Zip64LocatorSize = 20
  private val Zip64EndSize = 56

  private case class Directory(entryCount: Long, size: Long, offset: Long)

  def validate(path: Path, maxBytes: Int): Either[ZipException, Unit] = {
    val before =
      Files.readAttributes(path, classOf[BasicFileAttributes], NOFOLLOW_LINKS)
    for {
      _ <- Either.cond(
        before.isRegularFile,
        (),
        new ZipException("ZIP input is not a regular file")
      )
      size <- Using
        .resource(new RandomAccessFile(path.toFile, "r"))(directorySize)
        .toRight(new ZipException("ZIP end of central directory not found"))
      _ <- Either.cond(
        size >= 0,
        (),
        new ZipException("Invalid ZIP central directory size")
      )
      _ <- Either.cond(
        size <= maxBytes,
        (),
        new ZipException(
          s"Reached the archive metadata limit of $maxBytes bytes before indexing the ZIP."
        )
      )
      _ <- Either.cond(
        unchanged(path, before),
        (),
        new ZipException("ZIP input changed while checking archive metadata")
      )
    } yield ()
  }

  private def directorySize(file: RandomAccessFile): Option[Long] = {
    val fileSize = file.length()
    val windowSize = fileSize.min(FooterWindow).toInt
    val windowOffset = fileSize - windowSize
    val footer = readAt(file, windowOffset, windowSize)
    ((windowSize - EndSize) to 0 by -1).iterator
      .filter(index => footer.getInt(index) == EndSignature)
      .flatMap { index =>
        val endOffset = windowOffset + index
        val legacy = Directory(
          unsignedShort(footer, index + 10),
          unsignedInt(footer, index + 12),
          unsignedInt(footer, index + 16)
        )
        val commentSize = unsignedShort(footer, index + 20)
        Option.when(
          commentSize == fileSize - endOffset - EndSize ||
            hasPaddedEnd(file, fileSize, endOffset, legacy)
        )(
          zip64Directory(file, fileSize, endOffset, legacy)
            .getOrElse(legacy)
            .size
        )
      }
      .nextOption()
  }

  private def unchanged(path: Path, before: BasicFileAttributes): Boolean = {
    val after =
      Files.readAttributes(path, classOf[BasicFileAttributes], NOFOLLOW_LINKS)
    after.isRegularFile && before.fileKey() == after.fileKey() &&
    before.size() == after.size() && before.lastModifiedTime() == after
      .lastModifiedTime()
  }

  private def hasPaddedEnd(
      file: RandomAccessFile,
      fileSize: Long,
      endOffset: Long,
      directory: Directory
  ): Boolean = {
    val centralOffset = endOffset - directory.size
    val localOffset = centralOffset - directory.offset
    recordAt(file, fileSize, centralOffset, 4, CentralSignature).isDefined &&
    recordAt(file, fileSize, localOffset, 4, LocalSignature).isDefined
  }

  private def zip64Directory(
      file: RandomAccessFile,
      fileSize: Long,
      endOffset: Long,
      legacy: Directory
  ): Option[Directory] =
    for {
      locator <- recordAt(
        file,
        fileSize,
        endOffset - Zip64LocatorSize,
        Zip64LocatorSize,
        Zip64LocatorSignature
      )
      end <- recordAt(
        file,
        fileSize,
        locator.getLong(8),
        Zip64EndSize,
        Zip64EndSignature
      )
      directory = Directory(end.getLong(32), end.getLong(40), end.getLong(48))
      // A ZIP64 record is usable only when legacy fields agree or carry sentinels.
      if legacy.entryCount == 0xffff || legacy.entryCount == directory.entryCount
      if legacy.size == 0xffffffffL || legacy.size == directory.size
      if legacy.offset == 0xffffffffL || legacy.offset == directory.offset
    } yield directory

  private def recordAt(
      file: RandomAccessFile,
      fileSize: Long,
      offset: Long,
      length: Int,
      signature: Int
  ): Option[ByteBuffer] =
    Option
      .when(offset >= 0 && offset <= fileSize - length)(
        readAt(file, offset, length)
      )
      .filter(_.getInt(0) == signature)

  private def readAt(
      file: RandomAccessFile,
      offset: Long,
      length: Int
  ): ByteBuffer = {
    val bytes = new Array[Byte](length)
    file.seek(offset)
    file.readFully(bytes)
    ByteBuffer.wrap(bytes).order(LITTLE_ENDIAN)
  }

  private def unsignedShort(buffer: ByteBuffer, index: Int): Int =
    java.lang.Short.toUnsignedInt(buffer.getShort(index))

  private def unsignedInt(buffer: ByteBuffer, index: Int): Long =
    java.lang.Integer.toUnsignedLong(buffer.getInt(index))
}
