package ph.samson.atbp.dmarc

import java.io.ByteArrayInputStream
import java.io.DataInputStream
import java.io.InputStream
import java.io.SequenceInputStream
import java.nio.ByteBuffer
import java.nio.ByteOrder.LITTLE_ENDIAN
import java.nio.channels.Channels
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Objects
import java.util.zip.Inflater
import java.util.zip.InflaterInputStream
import java.util.zip.ZipEntry
import java.util.zip.ZipException
import scala.annotation.tailrec

private[dmarc] object DmarcZip {
  private val EndSize = 22
  private val CentralSize = 46
  private val LocalSize = 30
  private val Zip64LocatorSize = 20
  private val Zip64EndSize = 56
  private val FooterWindow = EndSize + 65535 + 128
  private val EndSignature = 0x06054b50
  private val CentralSignature = 0x02014b50
  private val LocalSignature = 0x04034b50
  private val Zip64LocatorSignature = 0x07064b50
  private val Zip64EndSignature = 0x06064b50
  private val Zip64Int = 0xffffffffL

  private case class Directory(
      count: Long,
      size: Long,
      offset: Long,
      end: Long,
      singleDisk: Boolean
  )

  final case class Entry(
      name: String,
      flags: Int,
      method: Int,
      crc: Long,
      size: Long,
      compressedSize: Long,
      offset: Long
  )

  def read(
      file: FileChannel,
      maxMetadataBytes: Int
  ): Either[ZipException, DmarcZip] =
    for {
      directory <- findDirectory(file).toRight(
        new ZipException("ZIP end of central directory not found")
      )
      start = directory.end - directory.size
      _ <- check(
        directory.singleDisk,
        "Multi-disk ZIP archives are unsupported"
      )
      _ <- check(
        directory.size >= 0 && directory.size <= directory.end &&
          directory.offset >= 0 && directory.offset <= start &&
          directory.count >= 0 && directory.count <= directory.size / CentralSize,
        "Invalid ZIP central directory bounds"
      )
      _ <- check(
        directory.size <= maxMetadataBytes,
        s"Reached the archive metadata limit of $maxMetadataBytes bytes before parsing the ZIP central directory."
      )
      central = readAt(file, start, directory.size.toInt)
    } yield new DmarcZip(
      file,
      central,
      directory.count,
      start,
      start - directory.offset
    )

  private def findDirectory(file: FileChannel): Option[Directory] = {
    val fileSize = file.size()
    val windowSize = fileSize.min(FooterWindow).toInt
    val windowOffset = fileSize - windowSize
    val footer = readAt(file, windowOffset, windowSize)
    ((windowSize - EndSize) to 0 by -1).iterator
      .filter(index => footer.getInt(index) == EndSignature)
      .flatMap { index =>
        val end = windowOffset + index
        val legacy = Directory(
          u16(footer, index + 10),
          u32(footer, index + 12),
          u32(footer, index + 16),
          end,
          u16(footer, index + 4) == 0 && u16(footer, index + 6) == 0 &&
            u16(footer, index + 8) == u16(footer, index + 10)
        )
        val directory = zip64Directory(file, legacy).getOrElse(legacy)
        val commentSize = u16(footer, index + 20)
        val centralStart = directory.end - directory.size
        val padded = commentSize < fileSize - end - EndSize
        Option.when(
          commentSize == fileSize - end - EndSize ||
            (padded && centralStart >= 0 &&
              hasSignature(file, centralStart, directory.end, CentralSignature))
        )(directory)
      }
      .nextOption()
  }

  private def zip64Directory(
      file: FileChannel,
      legacy: Directory
  ): Option[Directory] = {
    val locatorOffset = legacy.end - Zip64LocatorSize
    for {
      locator <- recordAt(
        file,
        locatorOffset,
        legacy.end,
        Zip64LocatorSize,
        Zip64LocatorSignature
      )
      endOffset = locator.getLong(8)
      end <- recordAt(
        file,
        endOffset,
        locatorOffset,
        Zip64EndSize,
        Zip64EndSignature
      )
      if end.getLong(4) == locatorOffset - endOffset - 12
      count = end.getLong(32)
      directory = Directory(
        count,
        end.getLong(40),
        end.getLong(48),
        endOffset,
        legacy.singleDisk && locator.getInt(4) == 0 && locator.getInt(
          16
        ) == 1 &&
          end.getInt(16) == 0 && end.getInt(20) == 0 && end.getLong(24) == count
      )
      if legacy.count == 0xffff || legacy.count == directory.count
      if legacy.size == Zip64Int || legacy.size == directory.size
      if legacy.offset == Zip64Int || legacy.offset == directory.offset
    } yield directory
  }

  private def recordAt(
      file: FileChannel,
      offset: Long,
      end: Long,
      length: Int,
      signature: Int
  ): Option[ByteBuffer] =
    Option
      .when(offset >= 0 && offset <= end - length)(readAt(file, offset, length))
      .filter(_.getInt(0) == signature)

  private def hasSignature(
      file: FileChannel,
      offset: Long,
      end: Long,
      signature: Int
  ): Boolean = recordAt(file, offset, end, 4, signature).isDefined

  private def readAt(
      file: FileChannel,
      offset: Long,
      length: Int
  ): ByteBuffer = {
    val bytes = new Array[Byte](length)
    new DataInputStream(Channels.newInputStream(file.position(offset)))
      .readFully(bytes)
    ByteBuffer.wrap(bytes).order(LITTLE_ENDIAN)
  }

  private def u16(buffer: ByteBuffer, index: Int): Int =
    java.lang.Short.toUnsignedInt(buffer.getShort(index))

  private def u32(buffer: ByteBuffer, index: Int): Long =
    java.lang.Integer.toUnsignedLong(buffer.getInt(index))

  private def check(
      condition: Boolean,
      message: => String
  ): Either[ZipException, Unit] =
    Either.cond(condition, (), new ZipException(message))
}

private[dmarc] final class DmarcZip private (
    file: FileChannel,
    central: ByteBuffer,
    entryCount: Long,
    centralStart: Long,
    archiveStart: Long
) {
  import DmarcZip.*

  def entries: Iterator[Either[ZipException, Entry]] =
    Iterator.unfold(Option(0 -> entryCount)) {
      case Some((start, remaining)) =>
        if (remaining == 0 && start == central.limit()) None
        else if (remaining == 0 || start == central.limit())
          Some(Left(new ZipException("ZIP entry count mismatch")) -> None)
        else
          readEntry(start) match {
            case Left(error)          => Some(Left(error) -> None)
            case Right((entry, next)) =>
              Some(Right(entry) -> Some(next -> (remaining - 1)))
          }
      case None => None
    }

  private def readEntry(start: Int): Either[ZipException, (Entry, Int)] =
    for {
      _ <- check(
        central.limit() - start >= CentralSize && central.getInt(
          start
        ) == CentralSignature,
        "Invalid ZIP central directory entry"
      )
      nameSize = u16(central, start + 28)
      extraSize = u16(central, start + 30)
      commentSize = u16(central, start + 32)
      length = CentralSize + nameSize + extraSize + commentSize
      _ <- check(
        length <= central.limit() - start,
        "Truncated ZIP central directory entry"
      )
      nameStart = start + CentralSize
      name = UTF_8
        .newDecoder()
        .decode(central.slice(nameStart, nameSize))
        .toString
      size = u32(central, start + 24)
      compressedSize = u32(central, start + 20)
      offset = u32(central, start + 42)
      disk = u16(central, start + 34)
      zip64 <-
        if (
          size == Zip64Int || compressedSize == Zip64Int || offset == Zip64Int || disk == 0xffff
        )
          zip64Extra(
            central.slice(nameStart + nameSize, extraSize).order(LITTLE_ENDIAN)
          )
        else Right(ByteBuffer.allocate(0))
      expanded <- entrySize(zip64, size)
      compressed <- entrySize(zip64, compressedSize)
      localOffset <- entrySize(zip64, offset)
      _ <- check(
        disk == 0 || (disk == 0xffff && zip64.remaining() >= 4 && zip64
          .getInt() == 0),
        "Multi-disk ZIP archives are unsupported"
      )
    } yield Entry(
      name,
      u16(central, start + 8),
      u16(central, start + 10),
      u32(central, start + 16),
      expanded,
      compressed,
      localOffset
    ) -> (start + length)

  @tailrec
  private def zip64Extra(extra: ByteBuffer): Either[ZipException, ByteBuffer] =
    if (extra.remaining() < 4)
      Left(new ZipException("Missing ZIP64 entry information"))
    else {
      val start = extra.position()
      val id = u16(extra, start)
      val size = u16(extra, start + 2)
      val data = start + 4
      if (size > extra.limit() - data)
        Left(new ZipException("Truncated ZIP extra field"))
      else if (id == 1) Right(extra.slice(data, size).order(LITTLE_ENDIAN))
      else zip64Extra(extra.position(data + size))
    }

  private def entrySize(
      zip64: ByteBuffer,
      legacy: Long
  ): Either[ZipException, Long] =
    if (legacy != Zip64Int) Right(legacy)
    else
      for {
        _ <- check(zip64.remaining() >= 8, "Truncated ZIP64 entry information")
        value = zip64.getLong()
        _ <- check(value >= 0, "Invalid ZIP64 entry size or offset")
      } yield value

  def open(entry: Entry): Either[ZipException, InputStream] =
    for {
      _ <- check(
        (entry.flags & 1) == 0,
        "Encrypted ZIP members are unsupported"
      )
      _ <- check(
        entry.offset <= centralStart - archiveStart - LocalSize,
        "Invalid ZIP member offset"
      )
      offset = archiveStart + entry.offset
      header = readAt(file, offset, LocalSize)
      _ <- check(
        header.getInt(0) == LocalSignature && u16(header, 8) == entry.method,
        "Invalid ZIP local file header"
      )
      start = offset + LocalSize
      headerTail = u16(header, 26) + u16(header, 28)
      _ <- check(
        headerTail <= centralStart - start &&
          entry.compressedSize <= centralStart - start - headerTail,
        "ZIP member extends past the central directory"
      )
      input <- openCompressed(entry, start + headerTail)
    } yield input

  private def openCompressed(
      entry: Entry,
      start: Long
  ): Either[ZipException, InputStream] = {
    def memberStream: InputStream = {
      file.position(start)
      new MemberStream(start + entry.compressedSize)
    }
    entry.method match {
      case ZipEntry.STORED   => Right(memberStream)
      case ZipEntry.DEFLATED =>
        // The raw inflater can require one trailing byte after the deflate stream.
        val input = new SequenceInputStream(
          memberStream,
          new ByteArrayInputStream(Array[Byte](0))
        )
        val inflater = new Inflater(true)
        Right(new InflaterInputStream(input, inflater) {
          override def close(): Unit =
            try super.close()
            finally inflater.end()
        })
      case method =>
        Left(new ZipException(s"Unsupported ZIP compression method $method"))
    }
  }

  // The archive reader closes each member before opening the next one.
  private final class MemberStream(end: Long) extends InputStream {
    private val singleByte = new Array[Byte](1)

    override def read(): Int =
      if (read(singleByte, 0, 1) < 0) -1
      else java.lang.Byte.toUnsignedInt(singleByte(0))

    override def read(bytes: Array[Byte], offset: Int, length: Int): Int = {
      Objects.checkFromIndexSize(offset, length, bytes.length)
      val remaining = end - file.position()
      if (length == 0) 0
      else if (remaining <= 0) -1
      else
        file.read(ByteBuffer.wrap(bytes, offset, remaining.min(length).toInt))
    }
  }
}
