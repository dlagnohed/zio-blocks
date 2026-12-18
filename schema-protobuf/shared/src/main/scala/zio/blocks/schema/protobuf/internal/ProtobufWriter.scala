/*
 * Copyright 2024-2026 John A. De Goes and the ZIO Contributors
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package zio.blocks.schema.protobuf.internal

/**
 * A growable byte buffer that writes the Protobuf wire format. Lengths of
 * embedded messages are back-patched: `beginLength` reserves one byte and
 * `endLength` writes the varint length there, shifting the body when the length
 * needs more than one byte.
 */
private[protobuf] final class ProtobufWriter(private[this] var buf: Array[Byte]) {
  private[this] var count: Int = -1

  def isInUse: Boolean = count >= 0

  def release(): Unit = count = -1

  def reset(): Unit = count = 0

  def size: Int = count

  def toByteArray: Array[Byte] = java.util.Arrays.copyOf(buf, count)

  def writeByte(b: Int): Unit = {
    if (count >= buf.length) grow(count + 1)
    buf(count) = b.toByte
    count += 1
  }

  def writeRaw(bytes: Array[Byte]): Unit = {
    val len = bytes.length
    if (count + len > buf.length) grow(count + len)
    System.arraycopy(bytes, 0, buf, count, len)
    count += len
  }

  def writeRaw(bytes: Array[Byte], offset: Int, len: Int): Unit = {
    if (count + len > buf.length) grow(count + len)
    System.arraycopy(bytes, offset, buf, count, len)
    count += len
  }

  /** Writes `value` as an unsigned 32-bit varint (1 to 5 bytes). */
  def writeVarint32(value: Int): Unit = {
    if (count + 5 > buf.length) grow(count + 5)
    var v = value
    var p = count
    while ((v & ~0x7f) != 0) {
      buf(p) = ((v & 0x7f) | 0x80).toByte
      v >>>= 7
      p += 1
    }
    buf(p) = v.toByte
    count = p + 1
  }

  /** Writes `value` as an unsigned 64-bit varint (1 to 10 bytes). */
  def writeVarint64(value: Long): Unit = {
    if (count + 10 > buf.length) grow(count + 10)
    var v = value
    var p = count
    while ((v & ~0x7fL) != 0L) {
      buf(p) = ((v & 0x7f) | 0x80).toByte
      v >>>= 7
      p += 1
    }
    buf(p) = v.toByte
    count = p + 1
  }

  /** Writes an `int32`: a negative value is sign-extended to 10 bytes. */
  def writeInt32(value: Int): Unit =
    if (value >= 0) writeVarint32(value)
    else writeVarint64(value.toLong)

  def writeSInt32(value: Int): Unit = writeVarint32((value << 1) ^ (value >> 31))

  def writeSInt64(value: Long): Unit = writeVarint64((value << 1) ^ (value >> 63))

  def writeFixed32(value: Int): Unit = {
    if (count + 4 > buf.length) grow(count + 4)
    val p = count
    buf(p) = value.toByte
    buf(p + 1) = (value >> 8).toByte
    buf(p + 2) = (value >> 16).toByte
    buf(p + 3) = (value >> 24).toByte
    count = p + 4
  }

  def writeFixed64(value: Long): Unit = {
    if (count + 8 > buf.length) grow(count + 8)
    val p = count
    buf(p) = value.toByte
    buf(p + 1) = (value >> 8).toByte
    buf(p + 2) = (value >> 16).toByte
    buf(p + 3) = (value >> 24).toByte
    buf(p + 4) = (value >> 32).toByte
    buf(p + 5) = (value >> 40).toByte
    buf(p + 6) = (value >> 48).toByte
    buf(p + 7) = (value >> 56).toByte
    count = p + 8
  }

  def writeFloat(value: Float): Unit = writeFixed32(java.lang.Float.floatToRawIntBits(value))

  def writeDouble(value: Double): Unit = writeFixed64(java.lang.Double.doubleToRawLongBits(value))

  def writeBoolean(value: Boolean): Unit = writeByte(if (value) 1 else 0)

  /**
   * Writes `s` as a length-delimited UTF-8 string. A lone surrogate is written
   * as `?` (0x3F), as protobuf-java writes it.
   */
  def writeString(s: String): Unit = {
    val len    = s.length
    var length = 0
    var i      = 0
    while (i < len) {
      val c = s.charAt(i)
      if (c < 0x80) length += 1
      else if (c < 0x800) length += 2
      else if (c < 0xd800 || c > 0xdfff) length += 3
      else if (c <= 0xdbff && i + 1 < len && isLowSurrogate(s.charAt(i + 1))) {
        length += 4
        i += 1
      } else length += 1
      i += 1
    }
    writeVarint32(length)
    if (count + length > buf.length) grow(count + length)
    var p = count
    i = 0
    while (i < len) {
      val c = s.charAt(i)
      if (c < 0x80) {
        buf(p) = c.toByte
        p += 1
      } else if (c < 0x800) {
        buf(p) = (0xc0 | (c >> 6)).toByte
        buf(p + 1) = (0x80 | (c & 0x3f)).toByte
        p += 2
      } else if (c < 0xd800 || c > 0xdfff) {
        buf(p) = (0xe0 | (c >> 12)).toByte
        buf(p + 1) = (0x80 | ((c >> 6) & 0x3f)).toByte
        buf(p + 2) = (0x80 | (c & 0x3f)).toByte
        p += 3
      } else if (c <= 0xdbff && i + 1 < len && isLowSurrogate(s.charAt(i + 1))) {
        val cp = 0x10000 + (((c & 0x3ff) << 10) | (s.charAt(i + 1) & 0x3ff))
        buf(p) = (0xf0 | (cp >> 18)).toByte
        buf(p + 1) = (0x80 | ((cp >> 12) & 0x3f)).toByte
        buf(p + 2) = (0x80 | ((cp >> 6) & 0x3f)).toByte
        buf(p + 3) = (0x80 | (cp & 0x3f)).toByte
        p += 4
        i += 1
      } else {
        buf(p) = '?'.toByte
        p += 1
      }
      i += 1
    }
    count = p
  }

  /**
   * Reserves one byte for the length of the body that follows and returns its
   * position, which `endLength` takes.
   */
  def beginLength(): Int = {
    if (count >= buf.length) grow(count + 1)
    val mark = count
    count += 1
    mark
  }

  /**
   * Writes the length of the body written since `beginLength` returned `mark`,
   * shifting the body right when the length takes more than one byte.
   */
  def endLength(mark: Int): Unit = {
    val len = count - mark - 1
    if (len < 0x80) buf(mark) = len.toByte
    else {
      val extra = WireType.varint32Size(len) - 1
      if (count + extra > buf.length) grow(count + extra)
      System.arraycopy(buf, mark + 1, buf, mark + 1 + extra, len)
      count += extra
      var v = len
      var p = mark
      while ((v & ~0x7f) != 0) {
        buf(p) = ((v & 0x7f) | 0x80).toByte
        v >>>= 7
        p += 1
      }
      buf(p) = v.toByte
    }
  }

  private[this] def isLowSurrogate(c: Char): Boolean = c >= 0xdc00 && c <= 0xdfff

  private[this] def grow(required: Int): Unit =
    buf = java.util.Arrays.copyOf(buf, Math.max(buf.length << 1, required))
}
