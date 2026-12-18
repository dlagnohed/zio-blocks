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

/** Protobuf wire types, tag helpers and the limits of the format. */
private[protobuf] object WireType {
  final val VARINT = 0
  final val I64    = 1
  final val LEN    = 2
  final val SGROUP = 3
  final val EGROUP = 4
  final val I32    = 5

  /** The largest message field number, 2^29 - 1. */
  final val MaxFieldNumber = 536870911

  /** The first and last field numbers that Protobuf reserves. */
  final val FirstReservedNumber = 19000
  final val LastReservedNumber  = 19999

  /** The nesting limit of protobuf-java, counting messages and groups. */
  final val MaxDepth = 100

  /**
   * The digit limit of `BigInt` and `BigDecimal` strings (the JSON reader's).
   */
  final val MaxBigDigits = 307

  /** The largest absolute `BigDecimal` scale that decoding accepts. */
  final val MaxBigDecimalScale = 6177

  /** The tag of field `number` with wire type `wireType`. */
  def tag(number: Int, wireType: Int): Int = (number << 3) | wireType

  /**
   * The varint bytes of the tag of field `number` with wire type `wireType`.
   */
  def tagBytes(number: Int, wireType: Int): Array[Byte] = varint32Bytes(tag(number, wireType))

  /** The bytes of `value` as an unsigned 32-bit varint. */
  def varint32Bytes(value: Int): Array[Byte] = {
    val bytes = new Array[Byte](varint32Size(value))
    var v     = value
    var idx   = 0
    while ((v & ~0x7f) != 0) {
      bytes(idx) = ((v & 0x7f) | 0x80).toByte
      v >>>= 7
      idx += 1
    }
    bytes(idx) = v.toByte
    bytes
  }

  /** The number of bytes of `value` as an unsigned 32-bit varint. */
  def varint32Size(value: Int): Int =
    if ((value & 0xffffff80) == 0) 1
    else if ((value & 0xffffc000) == 0) 2
    else if ((value & 0xffe00000) == 0) 3
    else if ((value & 0xf0000000) == 0) 4
    else 5

  /** `value` printed as the unsigned 32-bit number that its bits encode. */
  def unsigned(value: Int): String = (value & 0xffffffffL).toString
}
