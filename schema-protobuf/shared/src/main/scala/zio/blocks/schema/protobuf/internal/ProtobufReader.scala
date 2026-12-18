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

import zio.blocks.schema.protobuf.ProtobufCodecError

/**
 * The bounded reader of the Protobuf wire format, the single entry point for
 * untrusted bytes. Every read is bounded by `limit`, the end of the current
 * range, field or packed run. A message body is the current frame: one range,
 * or several ranges (segments) of a message field that occurred more than once,
 * which `readTag` walks in occurrence order. `frames` saves the state of each
 * enclosing level, `ranges` is the stack of deferred payload ranges (one list
 * head per message slot, then `(start, end, previous)` triples) and
 * `openGroups` the field numbers of the groups that `skipField` has open.
 */
private[protobuf] final class ProtobufReader {
  import ProtobufReader._
  import WireType._

  private[this] var buf: Array[Byte] = null
  private[this] var pos: Int         = 0
  private[this] var limit: Int       = 0
  private[this] var segNext: Int     = 0
  private[this] var segEnd: Int      = 0
  private[this] val frames           = new Array[Int](4 * (MaxDepth + 1))
  private[this] var depth: Int       = 0
  private[this] var ranges           = new Array[Int](InitialRanges)
  private[this] var rangeTop: Int    = 0
  private[this] val openGroups       = new Array[Int](MaxDepth)
  private[this] var groupCount: Int  = 0
  private[this] var charBuf          = new Array[Char](64)

  def isInUse: Boolean = buf ne null

  def release(): Unit = buf = null

  /**
   * Starts reading the `length` bytes of `bytes` from `offset` as a root
   * message.
   */
  def reset(bytes: Array[Byte], offset: Int, length: Int): Unit = {
    buf = bytes
    pos = offset
    limit = offset + length
    segNext = 0
    segEnd = 0
    depth = 0
    rangeTop = 0
    groupCount = 0
    if (ranges.length > MaxRetainedRanges) ranges = new Array[Int](InitialRanges)
    if (charBuf.length > MaxRetainedChars) charBuf = new Array[Char](64)
  }

  /** The number of bytes left in the current range, field or packed run. */
  def remaining: Int = limit - pos

  /**
   * The length of the deferred-range stack's array, for tests of its growth and
   * its shrink in `reset`.
   */
  def rangeCapacity: Int = ranges.length

  /**
   * Reads the next tag of the current frame, moving to the next segment at the
   * end of a range, or returns 0 at the end of the frame.
   */
  def readTag(): Int = {
    if (pos >= limit) {
      while (pos >= limit && segNext != segEnd) {
        pos = ranges(segNext)
        limit = ranges(segNext + 1)
        segNext += 2
      }
      if (pos >= limit) return 0
    }
    val tag = readVarint32()
    checkTag(tag)
    tag
  }

  def readVarint32(): Int = {
    val p = pos
    if (p < limit) {
      val b = buf(p)
      if (b >= 0) {
        pos = p + 1
        return b.toInt
      }
    }
    readVarint64Slow().toInt
  }

  def readVarint64(): Long = {
    val p = pos
    if (p < limit) {
      val b = buf(p)
      if (b >= 0) {
        pos = p + 1
        return b.toLong
      }
    }
    readVarint64Slow()
  }

  private[this] def readVarint64Slow(): Long = {
    var result = 0L
    var shift  = 0
    var p      = pos
    while (shift < 64) {
      if (p >= limit) throw endOfInput
      val b = buf(p)
      p += 1
      result |= (b & 0x7fL) << shift
      if (b >= 0) {
        pos = p
        return result
      }
      shift += 7
    }
    error("Malformed varint")
  }

  def readSInt32(): Int = {
    val n = readVarint32()
    (n >>> 1) ^ -(n & 1)
  }

  def readSInt64(): Long = {
    val n = readVarint64()
    (n >>> 1) ^ -(n & 1L)
  }

  def readBoolean(): Boolean = readVarint64() != 0L

  def readFixed32(): Int = {
    val p = pos
    if (limit - p < 4) throw endOfInput
    pos = p + 4
    (buf(p) & 0xff) | (buf(p + 1) & 0xff) << 8 | (buf(p + 2) & 0xff) << 16 | buf(p + 3) << 24
  }

  def readFixed64(): Long = {
    val p = pos
    if (limit - p < 8) throw endOfInput
    pos = p + 8
    (buf(p) & 0xffL) | (buf(p + 1) & 0xffL) << 8 | (buf(p + 2) & 0xffL) << 16 | (buf(p + 3) & 0xffL) << 24 |
      (buf(p + 4) & 0xffL) << 32 | (buf(p + 5) & 0xffL) << 40 | (buf(p + 6) & 0xffL) << 48 | buf(p + 7).toLong << 56
  }

  def readFloat(): Float = java.lang.Float.intBitsToFloat(readFixed32())

  def readDouble(): Double = java.lang.Double.longBitsToDouble(readFixed64())

  /**
   * Reads a length that fits in the current range, field or packed run.
   */
  def readLength(): Int = {
    val len       = readVarint32()
    val remaining = limit - pos
    if (len < 0 || len > remaining) error(s"Length ${unsigned(len)} exceeds the $remaining remaining bytes")
    len
  }

  /** Reads a length-delimited string and validates its UTF-8 strictly. */
  def readString(): String = {
    val len = readLength()
    if (len == 0) ""
    else {
      val s = decodeUtf8(pos, len)
      pos += len
      s
    }
  }

  /** Reads a length-delimited field as a new byte array. */
  def readBytes(): Array[Byte] = {
    val len   = readLength()
    val bytes = new Array[Byte](len)
    System.arraycopy(buf, pos, bytes, 0, len)
    pos += len
    bytes
  }

  /**
   * Limits reading to the next `len` bytes, for a packed run, and returns the
   * old limit.
   */
  def pushLimit(len: Int): Int = {
    val old = limit
    limit = pos + len
    old
  }

  def popLimit(old: Int): Unit = limit = old

  /** Enters an embedded message of `len` bytes that is decoded now. */
  def enterMessage(len: Int): Unit = {
    saveFrame(pos + len)
    limit = pos + len
    segNext = 0
    segEnd = 0
  }

  /** Pushes `count` list heads of deferred ranges and returns their base. */
  def openRanges(count: Int): Int = {
    val base = rangeTop
    if (count > 0) {
      val top = base + count
      if (top > ranges.length) growRanges(top)
      java.util.Arrays.fill(ranges, base, top, -1)
      rangeTop = top
    }
    base
  }

  /**
   * Records the next `len` bytes under the list head `head` and moves past
   * them.
   */
  def addRange(head: Int, len: Int): Unit = {
    val top = rangeTop
    if (top + 3 > ranges.length) growRanges(top + 3)
    val start = pos
    ranges(top) = start
    ranges(top + 1) = start + len
    ranges(top + 2) = ranges(head)
    ranges(head) = top
    rangeTop = top + 3
    pos = start + len
  }

  /**
   * Forgets the ranges recorded under `head`, as a `oneof` case change does.
   */
  def dropRanges(head: Int): Unit = ranges(head) = -1

  /**
   * Enters the ranges recorded under `head` as one message body: one range in
   * place, or several as segments in occurrence order. Returns `false`, and
   * enters nothing, when no range is recorded.
   */
  def enterRanges(head: Int): Boolean = {
    val first = ranges(head)
    if (first < 0) false
    else {
      saveFrame(pos)
      if (ranges(first + 2) < 0) {
        pos = ranges(first)
        limit = ranges(first + 1)
        segNext = 0
        segEnd = 0
      } else {
        var count = 0
        var idx   = first
        while (idx >= 0) {
          count += 1
          idx = ranges(idx + 2)
        }
        val start = rangeTop
        val end   = start + (count << 1)
        if (end > ranges.length) growRanges(end)
        var dst = end
        idx = first
        while (idx >= 0) {
          dst -= 2
          ranges(dst) = ranges(idx)
          ranges(dst + 1) = ranges(idx + 1)
          idx = ranges(idx + 2)
        }
        rangeTop = end
        pos = ranges(start)
        limit = ranges(start + 1)
        segNext = start + 2
        segEnd = end
      }
      true
    }
  }

  /**
   * Enters an empty message body, for the zero-byte decode of an absent field.
   */
  def enterEmpty(): Unit = {
    saveFrame(pos)
    limit = pos
    segNext = 0
    segEnd = 0
  }

  /** Leaves the message entered last and restores the enclosing frame. */
  def exitMessage(): Unit = {
    depth -= 1
    val f = depth << 2
    pos = frames(f)
    limit = frames(f + 1)
    segNext = frames(f + 2)
    segEnd = frames(f + 3)
  }

  /** Pops the ranges stack down to `base`, the value `openRanges` returned. */
  def closeRanges(base: Int): Unit = rangeTop = base

  /**
   * Skips the field whose tag was just read, by its wire type. A group is
   * skipped up to its matching end-group tag by a loop with an explicit stack
   * of open groups, within the current range.
   */
  def skipField(tag: Int): Unit = (tag & 7) match {
    case VARINT => readVarint64(): Unit
    case I64    => skip(8)
    case LEN    => skip(readLength())
    case I32    => skip(4)
    case SGROUP => skipGroup(tag)
    case _      => error(s"Unexpected end-group tag ${unsigned(tag)}")
  }

  private[this] def skipGroup(startTag: Int): Unit = {
    openGroup(startTag)
    while (groupCount > 0) {
      if (pos >= limit) throw endOfInput
      val tag = readVarint32()
      checkTag(tag)
      (tag & 7) match {
        case VARINT => readVarint64(): Unit
        case I64    => skip(8)
        case LEN    => skip(readLength())
        case I32    => skip(4)
        case SGROUP => openGroup(tag)
        case _      =>
          val open = openGroups(groupCount - 1)
          if ((tag >>> 3) != open) {
            error(
              s"End-group tag ${unsigned(tag)} does not match start-group tag ${unsigned(WireType.tag(open, SGROUP))}"
            )
          }
          groupCount -= 1
      }
    }
  }

  private[this] def openGroup(tag: Int): Unit = {
    if (depth + groupCount == MaxDepth) throw nestingError
    openGroups(groupCount) = tag >>> 3
    groupCount += 1
  }

  private[this] def skip(n: Int): Unit = {
    if (limit - pos < n) throw endOfInput
    pos += n
  }

  private[this] def checkTag(tag: Int): Unit = {
    if ((tag >>> 3) == 0) error(s"Invalid tag ${unsigned(tag)}")
    val wireType = tag & 7
    if (wireType > 5) error(s"Invalid wire type $wireType in tag ${unsigned(tag)}")
  }

  private[this] def saveFrame(resume: Int): Unit = {
    if (depth == MaxDepth) throw nestingError
    val f = depth << 2
    frames(f) = resume
    frames(f + 1) = limit
    frames(f + 2) = segNext
    frames(f + 3) = segEnd
    depth += 1
  }

  private[this] def growRanges(required: Int): Unit =
    ranges = java.util.Arrays.copyOf(ranges, Math.max(ranges.length << 1, required))

  private[this] def decodeUtf8(offset: Int, len: Int): String = {
    if (charBuf.length < len) charBuf = new Array[Char](Math.max(charBuf.length << 1, len))
    val chars = charBuf
    val bytes = buf
    val end   = offset + len
    var i     = offset
    var n     = 0
    while (i < end) {
      val b = bytes(i)
      if (b >= 0) {
        chars(n) = b.toChar
        n += 1
        i += 1
      } else if ((b & 0xe0) == 0xc0) {
        if (i + 1 >= end) throw invalidUtf8
        val b2 = bytes(i + 1)
        if ((b & 0x1e) == 0 || (b2 & 0xc0) != 0x80) throw invalidUtf8
        chars(n) = (((b & 0x1f) << 6) | (b2 & 0x3f)).toChar
        n += 1
        i += 2
      } else if ((b & 0xf0) == 0xe0) {
        if (i + 2 >= end) throw invalidUtf8
        val b2 = bytes(i + 1)
        val b3 = bytes(i + 2)
        if ((b2 & 0xc0) != 0x80 || (b3 & 0xc0) != 0x80) throw invalidUtf8
        val cp = ((b & 0x0f) << 12) | ((b2 & 0x3f) << 6) | (b3 & 0x3f)
        if (cp < 0x800 || (cp >= 0xd800 && cp <= 0xdfff)) throw invalidUtf8
        chars(n) = cp.toChar
        n += 1
        i += 3
      } else if ((b & 0xf8) == 0xf0) {
        if (i + 3 >= end) throw invalidUtf8
        val b2 = bytes(i + 1)
        val b3 = bytes(i + 2)
        val b4 = bytes(i + 3)
        if ((b2 & 0xc0) != 0x80 || (b3 & 0xc0) != 0x80 || (b4 & 0xc0) != 0x80) throw invalidUtf8
        val cp = ((b & 0x07) << 18) | ((b2 & 0x3f) << 12) | ((b3 & 0x3f) << 6) | (b4 & 0x3f)
        if (cp < 0x10000 || cp > 0x10ffff) throw invalidUtf8
        val u = cp - 0x10000
        chars(n) = (0xd800 + (u >>> 10)).toChar
        chars(n + 1) = (0xdc00 + (u & 0x3ff)).toChar
        n += 2
        i += 4
      } else throw invalidUtf8
    }
    new String(chars, 0, n)
  }
}

private[protobuf] object ProtobufReader {
  final val InitialRanges     = 64
  final val MaxRetainedRanges = 262144
  final val MaxRetainedChars  = 262144

  def error(message: String): Nothing = throw new ProtobufCodecError(Nil, message)

  private def endOfInput: ProtobufCodecError = new ProtobufCodecError(Nil, "Unexpected end of input")

  private def nestingError: ProtobufCodecError =
    new ProtobufCodecError(Nil, s"Message nesting exceeds ${WireType.MaxDepth} levels")

  private def invalidUtf8: ProtobufCodecError = new ProtobufCodecError(Nil, "Invalid UTF-8 in string")
}
