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

package zio.blocks.schema.protobuf

import zio.blocks.schema.{Schema, SchemaError}
import zio.test._
import java.nio.ByteBuffer
import java.util.concurrent.ConcurrentHashMap
import scala.util.control.NonFatal

/**
 * Helpers of the protobuf specs: one derived codec per schema, hex, round trips
 * through arrays and buffers, and assertions on the full rendered error.
 */
object ProtobufTestUtils {
  private[this] val codecs = new ConcurrentHashMap[Schema[?], ProtobufCodec[?]]()

  /** The codec that `ProtobufFormat` derives for `schema`, derived once per schema. */
  def codecOf[A](implicit schema: Schema[A]): ProtobufCodec[A] =
    codecs
      .computeIfAbsent(schema, (s: Schema[?]) => s.derive(ProtobufFormat.deriver))
      .asInstanceOf[ProtobufCodec[A]]

  /** `bytes` as lower-case hex pairs separated by spaces, such as `08 96 01`. */
  def toHex(bytes: Array[Byte]): String = bytes.map(b => f"${b & 0xff}%02x").mkString(" ")

  /** The bytes of `hex`, ignoring whitespace. */
  def fromHex(hex: String): Array[Byte] = {
    val digits = hex.filterNot(_.isWhitespace)
    require(digits.length % 2 == 0, s"Odd number of hex digits in: $hex")
    digits.grouped(2).map(Integer.parseInt(_, 16).toByte).toArray
  }

  /** `hex` with single spaces between the pairs. */
  def normalize(hex: String): String = toHex(fromHex(hex))

  /**
   * Whether `a` and `b` are equal, comparing `Float` and `Double` values by
   * their raw bits, arrays (and `IArray`s) by their elements, and sequences of
   * the same kind element by element without recursion, so that long lists
   * compare; maps and sets use their own equality.
   */
  def equivalent(a: Any, b: Any): Boolean = (a, b) match {
    case (x: Float, y: Float)                               => floatBits(x) == floatBits(y)
    case (x: Double, y: Double)                             => doubleBits(x) == doubleBits(y)
    case (x: Array[?], y: Array[?])                         =>
      x.getClass == y.getClass && sameElements(x.iterator, y.iterator)
    case (x: collection.Map[?, ?], y: collection.Map[?, ?]) => x == y
    case (x: collection.Set[?], y: collection.Set[?])       => x == y
    case (x: collection.Seq[?], y: collection.Seq[?])       =>
      seqKind(x) == seqKind(y) && x.length == y.length && sameElements(x.iterator, y.iterator)
    case (x: Product, y: Product) if x.productArity > 0 =>
      x.getClass == y.getClass && x.productArity == y.productArity &&
      x.productIterator.zip(y.productIterator).forall { case (u, v) => equivalent(u, v) }
    case _ => a == b
  }

  private[this] def sameElements(xs: Iterator[?], ys: Iterator[?]): Boolean = {
    while (xs.hasNext && ys.hasNext) if (!equivalent(xs.next(), ys.next())) return false
    !xs.hasNext && !ys.hasNext
  }

  private[this] def seqKind(xs: collection.Seq[?]): String = xs match {
    case _: List[?]                               => "List"
    case _: Vector[?]                             => "Vector"
    case _: zio.blocks.chunk.Chunk[?]             => "Chunk"
    case _: collection.immutable.ArraySeq[?]      => "ArraySeq"
    case _: collection.mutable.ArraySeq[?]        => "mutable.ArraySeq"
    case other                                    => other.getClass.getName
  }

  def floatBits(x: Float): Int = java.lang.Float.floatToRawIntBits(x)

  def doubleBits(x: Double): Long = java.lang.Double.doubleToRawLongBits(x)

  /** Passes when `result` is `Right` of a value `equivalent` to `expected`. */
  def decodesTo[A](result: Either[SchemaError, A], expected: A): TestResult = result match {
    case Right(value) if equivalent(value, expected) => assertCompletes
    case other                                       => assertNever(s"Expected Right($expected), got $other")
  }

  /** Encodes `value` to `hex` and decodes `hex` to `value`, through arrays and buffers. */
  def roundTrip[A](value: A, hex: String, codec: ProtobufCodec[A]): TestResult =
    roundTrip(value, hex, value, codec)

  /** Encodes `value` to `hex` and decodes `hex` to `decoded`, through arrays and buffers. */
  def roundTrip[A](value: A, hex: String, decoded: A, codec: ProtobufCodec[A]): TestResult = {
    val encoded = codec.encode(value)
    assertTrue(toHex(encoded) == normalize(hex)) && encodesIntoBuffer(value, encoded, codec) &&
    decodesEverywhere(encoded, decoded, codec)
  }

  /** Encodes `value` and decodes the bytes back to it, through arrays and buffers. */
  def roundTrip[A](value: A, codec: ProtobufCodec[A]): TestResult = {
    val encoded = codec.encode(value)
    encodesIntoBuffer(value, encoded, codec) && decodesEverywhere(encoded, value, codec)
  }

  def roundTrip[A](value: A)(implicit schema: Schema[A]): TestResult = roundTrip(value, codecOf[A])

  def roundTrip[A](value: A, hex: String)(implicit schema: Schema[A]): TestResult =
    roundTrip(value, hex, codecOf[A])

  /** Encodes `value` and compares the bytes with `hex`, without decoding them. */
  def encodes[A](value: A, hex: String, codec: ProtobufCodec[A]): TestResult =
    assertTrue(toHex(codec.encode(value)) == normalize(hex))

  def encodes[A](value: A, hex: String)(implicit schema: Schema[A]): TestResult = encodes(value, hex, codecOf[A])

  /** Decodes `hex` to `expected`, through an array and heap and direct buffers. */
  def decodes[A](hex: String, expected: A, codec: ProtobufCodec[A]): TestResult =
    decodesEverywhere(fromHex(hex), expected, codec)

  def decodes[A](hex: String, expected: A)(implicit schema: Schema[A]): TestResult =
    decodes(hex, expected, codecOf[A])

  /** Decodes `bytes` to `expected`, through an array and heap and direct buffers. */
  def decodesEverywhere[A](bytes: Array[Byte], expected: A, codec: ProtobufCodec[A]): TestResult = {
    val padded = new Array[Byte](bytes.length + 6)
    System.arraycopy(bytes, 0, padded, 3, bytes.length)
    val heap   = ByteBuffer.wrap(padded, 3, bytes.length)
    val sliced = ByteBuffer.wrap(padded, 3, bytes.length).slice()
    val direct = ByteBuffer.allocateDirect(bytes.length + 2)
    direct.position(1)
    direct.put(bytes)
    direct.position(1)
    direct.limit(1 + bytes.length)
    decodesTo(codec.decode(bytes), expected) &&
    decodesTo(codec.decode(heap), expected) && assertTrue(heap.position() == 3) &&
    decodesTo(codec.decode(sliced), expected) && assertTrue(sliced.position() == 0) &&
    decodesTo(codec.decode(direct), expected) && assertTrue(direct.position() == 1 + bytes.length)
  }

  /** Decoding `hex` fails with exactly `message at: path`. */
  def decodeError[A](hex: String, message: String, path: String, codec: ProtobufCodec[A]): TestResult =
    decodeErrorBytes(fromHex(hex), message, path, codec)

  def decodeError[A](hex: String, message: String, path: String)(implicit schema: Schema[A]): TestResult =
    decodeError(hex, message, path, codecOf[A])

  /** Decoding `bytes` fails with exactly `message at: path`. */
  def decodeErrorBytes[A](bytes: Array[Byte], message: String, path: String, codec: ProtobufCodec[A]): TestResult =
    assertTrue(codec.decode(bytes).left.map(_.getMessage) == Left(s"$message at: $path"))

  /**
   * Decoding `hex` fails at `path` with the message of the exception that
   * `call` throws on this platform, by the rule of 10.1. Fails with `the call
   * did not fail` when `call` returns.
   */
  def passedThroughError[A](hex: String, path: String, codec: ProtobufCodec[A])(call: => Any): TestResult =
    thrownMessage(call) match {
      case Some(message) => decodeError(hex, message, path, codec)
      case _             => assertNever("the call did not fail")
    }

  def passedThroughError[A](hex: String, path: String)(call: => Any)(implicit schema: Schema[A]): TestResult =
    passedThroughError(hex, path, codecOf[A])(call)

  /** The message of what `call` throws, or `<class>: (no message)` when it has none (10.1). */
  def thrownMessage(call: => Any): Option[String] =
    try {
      call
      None
    } catch {
      case error if NonFatal(error) =>
        val message = error.getMessage
        Some(if (message eq null) s"${error.getClass.getName}: (no message)" else message)
    }

  private[this] def encodesIntoBuffer[A](value: A, encoded: Array[Byte], codec: ProtobufCodec[A]): TestResult = {
    val heap = ByteBuffer.allocate(encoded.length + 8)
    heap.position(4)
    codec.encode(value, heap)
    val written = java.util.Arrays.copyOfRange(heap.array, 4, heap.position())
    assertTrue(heap.position() == 4 + encoded.length, toHex(written) == toHex(encoded))
  }
}
