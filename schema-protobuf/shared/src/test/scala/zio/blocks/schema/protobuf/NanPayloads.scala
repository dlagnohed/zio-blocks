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
import zio.blocks.schema.{DynamicValue, PrimitiveValue, Schema}
import zio.blocks.schema.protobuf.ProtobufTestUtils._

/**
 * NaNs with a payload in every position that a `Float` or a `Double` takes in a
 * message, for the platform specs of design 4.2: `JvmGoldenVectorsSpec` checks
 * that the JVM keeps every bit, and `JsFloatSpec` pins what Scala.js does.
 *
 * The positions cover each way the codec holds a value. A record field and an
 * optional field pass through schema's `Registers` when they are decoded and
 * when they are encoded; a map entry, an `Either` or union member and a
 * `DynamicValue` primitive pass through them only when decoded; a top-level
 * value and the elements of repeated fields never do.
 *
 * `value` builds its value without varargs (`x :: Nil`, `Array.fill`,
 * `Chunk.single`): on Scala.js the arguments of `Array(x)`, `Vector(x)` or
 * `Chunk(x)` pass through a JavaScript array, where V8 sets the quiet bit of a
 * signaling NaN before any codec sees it (`JsFloatSpec`).
 */
object NanPayloads {

  /** A quiet `Float` NaN with the payload 1. */
  final val QuietFloat = 0x7fc00001

  /** A signaling `Float` NaN with the payload 1. */
  final val SignalingFloat = 0x7f800001

  /** A quiet `Double` NaN with the payload 1. */
  final val QuietDouble = 0x7ff8000000000001L

  /** A signaling `Double` NaN with the payload 1. */
  final val SignalingDouble = 0x7ff0000000000001L

  case class Fields(f: Float, d: Double)
  object Fields {
    implicit val schema: Schema[Fields] = Schema.derived
  }

  case class Optionals(f: Option[Float], d: Option[Double])
  object Optionals {
    implicit val schema: Schema[Optionals] = Schema.derived
  }

  case class Lists(f: List[Float], d: List[Double])
  object Lists {
    implicit val schema: Schema[Lists] = Schema.derived
  }

  case class Arrays(f: Array[Float], d: Array[Double])
  object Arrays {
    implicit val schema: Schema[Arrays] = Schema.derived
  }

  case class Chunks(f: Chunk[Float], d: Chunk[Double])
  object Chunks {
    implicit val schema: Schema[Chunks] = Schema.derived
  }

  case class MapValues(f: Map[String, Float], d: Map[String, Double])
  object MapValues {
    implicit val schema: Schema[MapValues] = Schema.derived
  }

  case class MapKeys(f: Map[Float, String], d: Map[Double, String])
  object MapKeys {
    implicit val schema: Schema[MapKeys] = Schema.derived
  }

  case class FloatEither(e: Either[Float, String])
  object FloatEither {
    implicit val schema: Schema[FloatEither] = Schema.derived
  }

  case class DoubleEither(e: Either[Double, String])
  object DoubleEither {
    implicit val schema: Schema[DoubleEither] = Schema.derived
  }

  /**
   * `Float | String`, whose members are `string string = 1;` and
   * `float float = 2;`.
   */
  val floatUnion: Schema[Float | String] = Schema.derived

  /**
   * `Double | String`, whose members are `string string = 1;` and
   * `double double = 2;`.
   */
  val doubleUnion: Schema[Double | String] = Schema.derived

  /**
   * A position of a `Float`: `hex(bits)` is the encoding of the value that
   * `value` builds around a `Float` with the raw bits `bits`, and `bitsOf`
   * gives the raw bits of the `Float` in a decoded value.
   */
  final case class FloatPosition[A](
    name: String,
    codec: ProtobufCodec[A],
    hex: Int => String,
    value: Float => A,
    bitsOf: A => Int
  )

  /**
   * A position of a `Double`, as `FloatPosition` describes one of a `Float`.
   */
  final case class DoublePosition[A](
    name: String,
    codec: ProtobufCodec[A],
    hex: Long => String,
    value: Double => A,
    bitsOf: A => Long
  )

  /** The 4 bytes of `bits`, little-endian, as hex. */
  def le32(bits: Int): String = toHex(Array.tabulate(4)(i => (bits >>> (8 * i)).toByte))

  /** The 8 bytes of `bits`, little-endian, as hex. */
  def le64(bits: Long): String = toHex(Array.tabulate(8)(i => (bits >>> (8 * i)).toByte))

  private[this] def unexpected(kind: String, value: Any): Nothing =
    throw new AssertionError(s"Expected $kind, got $value")

  val floatPositions: List[FloatPosition[?]] = List(
    FloatPosition[Float]("a top-level Float", codecOf[Float], b => s"0d ${le32(b)}", f => f, floatBits),
    FloatPosition[Fields](
      "a record field",
      codecOf[Fields],
      b => s"0d ${le32(b)}",
      Fields(_, 0.0),
      v => floatBits(v.f)
    ),
    FloatPosition[Optionals](
      "an optional field",
      codecOf[Optionals],
      b => s"0d ${le32(b)}",
      f => Optionals(Some(f), None),
      v => floatBits(v.f.getOrElse(unexpected("Some", None)))
    ),
    FloatPosition[Lists](
      "an element of a List",
      codecOf[Lists],
      b => s"0a 04 ${le32(b)}",
      f => Lists(f :: Nil, Nil),
      v => floatBits(v.f.head)
    ),
    FloatPosition[Arrays](
      "an element of an Array",
      codecOf[Arrays],
      b => s"0a 04 ${le32(b)}",
      f => Arrays(Array.fill(1)(f), Array.empty),
      v => floatBits(v.f(0))
    ),
    FloatPosition[Chunks](
      "an element of a Chunk",
      codecOf[Chunks],
      b => s"0a 04 ${le32(b)}",
      f => Chunks(Chunk.single(f), Chunk.empty),
      v => floatBits(v.f(0))
    ),
    FloatPosition[MapValues](
      "a map<> value",
      codecOf[MapValues],
      b => s"0a 08 0a 01 6b 15 ${le32(b)}",
      f => MapValues(Map("k" -> f), Map.empty),
      v => floatBits(v.f("k"))
    ),
    FloatPosition[MapKeys](
      "the key of a declared entry",
      codecOf[MapKeys],
      b => s"0a 08 0d ${le32(b)} 12 01 76",
      f => MapKeys(Map(f -> "v"), Map.empty),
      v => floatBits(v.f.head._1)
    ),
    FloatPosition[FloatEither](
      "an Either member",
      codecOf[FloatEither],
      b => s"0a 05 0d ${le32(b)}",
      f => FloatEither(Left(f)),
      v =>
        v.e match {
          case Left(f) => floatBits(f)
          case other   => unexpected("Left", other)
        }
    ),
    FloatPosition[Float | String](
      "a union member",
      codecOf(using floatUnion),
      b => s"15 ${le32(b)}",
      f => f,
      {
        case f: Float => floatBits(f)
        case other    => unexpected("a Float", other)
      }
    ),
    FloatPosition[DynamicValue](
      "a DynamicValue primitive",
      codecOf[DynamicValue],
      b => s"3d ${le32(b)}",
      f => DynamicValue.Primitive(PrimitiveValue.Float(f)),
      {
        case DynamicValue.Primitive(PrimitiveValue.Float(f)) => floatBits(f)
        case other                                           => unexpected("a Float primitive", other)
      }
    )
  )

  val doublePositions: List[DoublePosition[?]] = List(
    DoublePosition[Double]("a top-level Double", codecOf[Double], b => s"09 ${le64(b)}", d => d, doubleBits),
    DoublePosition[Fields](
      "a record field",
      codecOf[Fields],
      b => s"11 ${le64(b)}",
      Fields(0.0f, _),
      v => doubleBits(v.d)
    ),
    DoublePosition[Optionals](
      "an optional field",
      codecOf[Optionals],
      b => s"11 ${le64(b)}",
      d => Optionals(None, Some(d)),
      v => doubleBits(v.d.getOrElse(unexpected("Some", None)))
    ),
    DoublePosition[Lists](
      "an element of a List",
      codecOf[Lists],
      b => s"12 08 ${le64(b)}",
      d => Lists(Nil, d :: Nil),
      v => doubleBits(v.d.head)
    ),
    DoublePosition[Arrays](
      "an element of an Array",
      codecOf[Arrays],
      b => s"12 08 ${le64(b)}",
      d => Arrays(Array.empty, Array.fill(1)(d)),
      v => doubleBits(v.d(0))
    ),
    DoublePosition[Chunks](
      "an element of a Chunk",
      codecOf[Chunks],
      b => s"12 08 ${le64(b)}",
      d => Chunks(Chunk.empty, Chunk.single(d)),
      v => doubleBits(v.d(0))
    ),
    DoublePosition[MapValues](
      "a map<> value",
      codecOf[MapValues],
      b => s"12 0c 0a 01 6b 11 ${le64(b)}",
      d => MapValues(Map.empty, Map("k" -> d)),
      v => doubleBits(v.d("k"))
    ),
    DoublePosition[MapKeys](
      "the key of a declared entry",
      codecOf[MapKeys],
      b => s"12 0c 09 ${le64(b)} 12 01 76",
      d => MapKeys(Map.empty, Map(d -> "v")),
      v => doubleBits(v.d.head._1)
    ),
    DoublePosition[DoubleEither](
      "an Either member",
      codecOf[DoubleEither],
      b => s"0a 09 09 ${le64(b)}",
      d => DoubleEither(Left(d)),
      v =>
        v.e match {
          case Left(d) => doubleBits(d)
          case other   => unexpected("Left", other)
        }
    ),
    DoublePosition[Double | String](
      "a union member",
      codecOf(using doubleUnion),
      b => s"11 ${le64(b)}",
      d => d,
      {
        case d: Double => doubleBits(d)
        case other     => unexpected("a Double", other)
      }
    ),
    DoublePosition[DynamicValue](
      "a DynamicValue primitive",
      codecOf[DynamicValue],
      b => s"41 ${le64(b)}",
      d => DynamicValue.Primitive(PrimitiveValue.Double(d)),
      {
        case DynamicValue.Primitive(PrimitiveValue.Double(d)) => doubleBits(d)
        case other                                            => unexpected("a Double primitive", other)
      }
    )
  )
}
