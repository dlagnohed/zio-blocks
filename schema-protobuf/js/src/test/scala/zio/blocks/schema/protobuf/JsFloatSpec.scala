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

import zio.blocks.chunk.Chunk
import zio.blocks.schema.SchemaBaseSpec
import zio.blocks.schema.protobuf.NanPayloads._
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.test._

/**
 * What Scala.js does with NaN payloads (design 4.2), as measured with
 * Scala.js 1.23.0 on Node 26.15.0 and this module's test linker, which runs
 * without the optimizer. The JVM keeps every bit everywhere
 * (`JvmGoldenVectorsSpec`).
 *
 *   - The codec keeps a payload where it moves the value as a value: a
 *     top-level `Float` or `Double` and the elements of repeated fields when
 *     it decodes, and also map entries, `oneof` and `Either` members and
 *     `DynamicValue` primitives when it encodes. A `Float` lives in a JS
 *     number, and the conversion sets the quiet bit, so the signaling NaN
 *     `0x7f800001` comes back as `0x7fc00001`. A `Double` keeps every bit.
 *   - The payload is lost where the codec keeps the value in a primitive
 *     register of schema's `Registers`, whose Scala.js implementation stores
 *     the canonical NaN (a known bug in schema 0.0.58; `NanPayloads` lists the
 *     positions).
 *   - Outside the codec, V8 sets the quiet bit of a signaling NaN that it
 *     stores in a JavaScript array of numbers, which Scala.js creates for the
 *     arguments of `Array(x)`, `Vector(x)` and `Chunk(x)`.
 *
 * ECMAScript lets an engine write any NaN encoding into a typed array, so
 * other engines may differ. The Scala.js optimizer also folds a constant such
 * as `intBitsToFloat(0x7fc00001)` to the literal `NaN` at link time, which is
 * why `floatOf` and `doubleOf` are `@noinline`. If this spec fails after an
 * upgrade of Scala.js, Node or schema, the docs page must change with it.
 */
object JsFloatSpec extends SchemaBaseSpec {

  /** The `Float` with the raw bits `bits`, built at run time. */
  @noinline private[this] def floatOf(bits: Int): Float = java.lang.Float.intBitsToFloat(bits)

  /** The `Double` with the raw bits `bits`, built at run time. */
  @noinline private[this] def doubleOf(bits: Long): Double = java.lang.Double.longBitsToDouble(bits)

  /** What Scala.js keeps of the `Float` NaN `bits`: the canonical NaN through registers, else `bits` made quiet. */
  private[this] def keptFloat(bits: Int, throughRegisters: Boolean): Int =
    if (throughRegisters) CanonicalFloat else bits | 0x00400000

  /** What Scala.js keeps of the `Double` NaN `bits`: the canonical NaN through registers, else every bit. */
  private[this] def keptDouble(bits: Long, throughRegisters: Boolean): Long =
    if (throughRegisters) CanonicalDouble else bits

  private[this] def behaviour(decodesInRegisters: Boolean, encodesFromRegisters: Boolean): String =
    (if (decodesInRegisters) "decodes to the canonical NaN" else "decodes the payload") + " and " +
      (if (encodesFromRegisters) "encodes the canonical NaN" else "encodes the payload")

  private[this] def floatPosition[A](position: FloatPosition[A]): Spec[Any, Nothing] =
    test(s"${position.name} ${behaviour(position.decodesInRegisters, position.encodesFromRegisters)}") {
      List(QuietFloat, SignalingFloat).map { bits =>
        val decoded = keptFloat(bits, position.decodesInRegisters)
        val encoded = keptFloat(bits, position.encodesFromRegisters)
        assertTrue(
          position.codec.decode(fromHex(position.hex(bits))).map(position.bitsOf) == Right(decoded),
          toHex(position.codec.encode(position.value(floatOf(bits)))) == normalize(position.hex(encoded))
        )
      }.reduce(_ && _)
    }

  private[this] def doublePosition[A](position: DoublePosition[A]): Spec[Any, Nothing] =
    test(s"${position.name} ${behaviour(position.decodesInRegisters, position.encodesFromRegisters)}") {
      List(QuietDouble, SignalingDouble).map { bits =>
        val decoded = keptDouble(bits, position.decodesInRegisters)
        val encoded = keptDouble(bits, position.encodesFromRegisters)
        assertTrue(
          position.codec.decode(fromHex(position.hex(bits))).map(position.bitsOf) == Right(decoded),
          toHex(position.codec.encode(position.value(doubleOf(bits)))) == normalize(position.hex(encoded))
        )
      }.reduce(_ && _)
    }

  def spec: Spec[TestEnvironment, Any] = suite("JsFloatSpec")(
    test("decoding the Float root 0d 01 00 c0 7f keeps the payload, and re-encoding writes the same bytes") {
      val codec   = codecOf[Float]
      val decoded = codec.decode(fromHex("0d 01 00 c0 7f"))
      assertTrue(
        decoded.map(floatBits) == Right(0x7fc00001),
        decoded.map(value => toHex(codec.encode(value))) == Right("0d 01 00 c0 7f")
      )
    },
    test("decoding the Double root 09 01 00 00 00 00 00 f8 7f keeps the payload, and re-encoding writes the same bytes") {
      val codec   = codecOf[Double]
      val decoded = codec.decode(fromHex("09 01 00 00 00 00 00 f8 7f"))
      assertTrue(
        decoded.map(doubleBits) == Right(0x7ff8000000000001L),
        decoded.map(value => toHex(codec.encode(value))) == Right("09 01 00 00 00 00 00 f8 7f")
      )
    },
    test("the signaling Float root 0d 01 00 80 7f becomes quiet: it decodes to 0x7fc00001 and re-encodes as 0d 01 00 c0 7f") {
      val codec   = codecOf[Float]
      val decoded = codec.decode(fromHex("0d 01 00 80 7f"))
      assertTrue(
        decoded.map(floatBits) == Right(0x7fc00001),
        decoded.map(value => toHex(codec.encode(value))) == Right("0d 01 00 c0 7f")
      )
    },
    test("the signaling Double root 09 01 00 00 00 00 00 f0 7f keeps every bit") {
      val codec   = codecOf[Double]
      val decoded = codec.decode(fromHex("09 01 00 00 00 00 00 f0 7f"))
      assertTrue(
        decoded.map(doubleBits) == Right(0x7ff0000000000001L),
        decoded.map(value => toHex(codec.encode(value))) == Right("09 01 00 00 00 00 00 f0 7f")
      )
    },
    test("a signaling Double in the arguments of Array(x), Vector(x) or Chunk(x) is quiet before any codec sees it") {
      val nan = doubleOf(SignalingDouble)
      assertTrue(
        doubleBits(nan) == SignalingDouble,
        doubleBits(Array(nan)(0)) == QuietDouble,
        doubleBits(Vector(nan).head) == QuietDouble,
        doubleBits(Chunk(nan)(0)) == QuietDouble,
        doubleBits(Array.fill(1)(nan)(0)) == SignalingDouble,
        doubleBits(Chunk.single(nan)(0)) == SignalingDouble
      )
    },
    suite("each position of a Float, for a quiet and a signaling NaN")(floatPositions.map(floatPosition(_))*),
    suite("each position of a Double, for a quiet and a signaling NaN")(doublePositions.map(doublePosition(_))*)
  )
}
