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
import zio.blocks.maybe.Maybe
import zio.blocks.schema.{DynamicValue, Modifier, PrimitiveValue, Schema}
import zio.blocks.typeid.TypeId
import java.time._
import java.util.{Currency, UUID}

/**
 * The golden vectors: values with the exact bytes the codec writes for them.
 * The JVM and JS runs check every entry (`GoldenVectorsSpec`), the `.proto`
 * tests compile each entry's `protoFile`, and the protobuf-java interop tests
 * replay every entry through Google's implementation. NaN payloads are not
 * here, because Scala.js makes a signaling `Float` NaN quiet: `NanPayloads`
 * lists the positions, and `JvmGoldenVectorsSpec` and `JsFloatSpec` check them.
 */
object GoldenVectors {

  /**
   * `value` encodes to `hex` with `codec`, and `hex` decodes to `decoded`
   * (floating-point values compared by their raw bits).
   */
  final case class GoldenVector[A](name: String, value: A, codec: ProtobufCodec[A], hex: String, decoded: A)

  case class Point(x: Int, y: Int)
  object Point {
    implicit val schema: Schema[Point] = Schema.derived
  }

  case class Line(start: Point, end: Point, label: String)
  object Line {
    implicit val schema: Schema[Line] = Schema.derived
  }

  case class Drawing(title: String, line: Line, layer: Long)
  object Drawing {
    implicit val schema: Schema[Drawing] = Schema.derived
  }

  case class Event(at: Instant, took: Duration, done: Unit)
  object Event {
    implicit val schema: Schema[Event] = Schema.derived
  }

  case class Renumbered(
    @Modifier.config("protobuf.field-id", "3") count: Int,
    @Modifier.config("protobuf.field-id", "1") name: String
  )
  object Renumbered {
    implicit val schema: Schema[Renumbered] = Schema.derived
  }

  case class Mixed(flag: Boolean, letter: Char, text: String, ratio: Double, total: Long, id: UUID)
  object Mixed {
    implicit val schema: Schema[Mixed] = Schema.derived
  }

  case class IntField(value: Int)
  object IntField {
    implicit val schema: Schema[IntField] = Schema.derived
  }

  case class LongField(value: Long)
  object LongField {
    implicit val schema: Schema[LongField] = Schema.derived
  }

  case class Optionals(a: Option[Int], b: Option[String], c: Option[Point])
  object Optionals {
    implicit val schema: Schema[Optionals] = Schema.derived
  }

  case class Maybes(a: Maybe[Int], b: Maybe[String])
  object Maybes {
    implicit val schema: Schema[Maybes] = Schema.derived
  }

  case class Repeated(ints: List[Int], doubles: Vector[Double], flags: Array[Boolean], names: List[String])
  object Repeated {
    implicit val schema: Schema[Repeated] = Schema.derived
  }

  case class Blobs(chunk: Chunk[Byte], array: Array[Byte])
  object Blobs {
    implicit val schema: Schema[Blobs] = Schema.derived
  }

  case class StringMap(m: Map[String, Int])
  object StringMap {
    implicit val schema: Schema[StringMap] = Schema.derived
  }

  case class DoubleMap(m: Map[Double, String])
  object DoubleMap {
    implicit val schema: Schema[DoubleMap] = Schema.derived
  }

  case class PointMap(m: Map[Point, Int])
  object PointMap {
    implicit val schema: Schema[PointMap] = Schema.derived
  }

  enum Color derives Schema {
    case Red, Green, Blue
  }

  case class Paint(color: Color, colors: List[Color])
  object Paint {
    implicit val schema: Schema[Paint] = Schema.derived
  }

  sealed trait Tone
  object Tone {
    sealed trait Warm  extends Tone
    case object Red    extends Warm
    case object Orange extends Warm
    case object Blue   extends Tone

    implicit val schema: Schema[Tone] = Schema.derived
  }

  enum Op derives Schema {
    case Minus
    @Modifier.config("protobuf.field-id", "-1")
    case `+`
    @Modifier.config("protobuf.field-id", "-2147483648")
    case `-`
  }

  case class Ops(ops: List[Op])
  object Ops {
    implicit val schema: Schema[Ops] = Schema.derived
  }

  case class OptOpt(o: Option[Option[Int]])
  object OptOpt {
    implicit val schema: Schema[OptOpt] = Schema.derived
  }

  case class OptList(o: Option[List[Int]])
  object OptList {
    implicit val schema: Schema[OptList] = Schema.derived
  }

  case class ListOpt(xs: List[Option[Int]])
  object ListOpt {
    implicit val schema: Schema[ListOpt] = Schema.derived
  }

  case class ListList(xs: List[List[Int]])
  object ListList {
    implicit val schema: Schema[ListList] = Schema.derived
  }

  case class ListOfMaps(xs: List[Map[String, Int]])
  object ListOfMaps {
    implicit val schema: Schema[ListOfMaps] = Schema.derived
  }

  case class MapList(m: Map[String, List[Int]])
  object MapList {
    implicit val schema: Schema[MapList] = Schema.derived
  }

  case class EitherOpt(e: Either[Option[Int], String])
  object EitherOpt {
    implicit val schema: Schema[EitherOpt] = Schema.derived
  }

  case class Age(years: Int)
  object Age {
    implicit val typeId: TypeId[Age] = TypeId.of[Age]
    implicit val schema: Schema[Age] = Schema[Int].transform[Age](Age(_), _.years)
  }

  case class Person(age: Age, ages: List[Age], best: Option[Age])
  object Person {
    implicit val schema: Schema[Person] = Schema.derived
  }

  case class Node(next: Option[Node])
  object Node {
    implicit val schema: Schema[Node] = Schema.derived
  }

  case class Tree(value: Int, children: List[Tree])
  object Tree {
    implicit val schema: Schema[Tree] = Schema.derived
  }

  sealed trait Expr
  object Expr {
    case class Lit(value: Int)              extends Expr
    case class Add(left: Expr, right: Expr) extends Expr

    implicit val schema: Schema[Expr] = Schema.derived
  }

  sealed trait Shape
  object Shape {
    case class Circle(radius: Double) extends Shape
    sealed trait Named                extends Shape
    case object A                     extends Named
    case object B                     extends Named

    implicit val schema: Schema[Shape] = Schema.derived
  }

  case class IntList(xs: List[Int])
  object IntList {
    implicit val schema: Schema[IntList] = Schema.derived
  }

  case class LongList(xs: List[Long])
  object LongList {
    implicit val schema: Schema[LongList] = Schema.derived
  }

  case class IntKeyMap(m: Map[Int, String])
  object IntKeyMap {
    implicit val schema: Schema[IntKeyMap] = Schema.derived
  }

  case class LongKeyMap(m: Map[Long, String])
  object LongKeyMap {
    implicit val schema: Schema[LongKeyMap] = Schema.derived
  }

  case class DynamicFields(
    one: DynamicValue,
    maybe: Option[DynamicValue],
    many: List[DynamicValue],
    byName: Map[String, DynamicValue],
    byValue: Map[DynamicValue, Int]
  )
  object DynamicFields {
    implicit val schema: Schema[DynamicFields] = Schema.derived
  }

  /**
   * The schema of the union `Int | String`, whose members are
   * `string string = 1;` and `int32 int = 2;`.
   */
  val unionSchema: Schema[Int | String] = Schema.derived

  private[this] def vector[A](name: String, value: A, hex: String)(implicit schema: Schema[A]): GoldenVector[A] =
    GoldenVector(name, value, ProtobufTestUtils.codecOf[A], hex, value)

  private[this] def lossy[A](name: String, value: A, hex: String, decoded: A)(implicit
    schema: Schema[A]
  ): GoldenVector[A] = GoldenVector(name, value, ProtobufTestUtils.codecOf[A], hex, decoded)

  private[this] val minusOne32 = "ff ff ff ff ff ff ff ff ff 01"

  val primitives: List[GoldenVector[?]] = List(
    vector("Unit", (), "0a 00"),
    vector("Boolean false", false, ""),
    vector("Boolean true", true, "08 01"),
    vector("Byte 0", 0: Byte, ""),
    vector("Byte 1", 1: Byte, "08 01"),
    vector("Byte -1", -1: Byte, s"08 $minusOne32"),
    vector("Byte max", Byte.MaxValue, "08 7f"),
    vector("Byte min", Byte.MinValue, "08 80 ff ff ff ff ff ff ff ff 01"),
    vector("Short 0", 0: Short, ""),
    vector("Short 300", 300: Short, "08 ac 02"),
    vector("Short max", Short.MaxValue, "08 ff ff 01"),
    vector("Short min", Short.MinValue, "08 80 80 fe ff ff ff ff ff ff 01"),
    vector("Int 0", 0, ""),
    vector("Int 1", 1, "08 01"),
    vector("Int 150", 150, "08 96 01"),
    vector("Int -1", -1, s"08 $minusOne32"),
    vector("Int max", Int.MaxValue, "08 ff ff ff ff 07"),
    vector("Int min", Int.MinValue, "08 80 80 80 80 f8 ff ff ff ff 01"),
    vector("Long 0", 0L, ""),
    vector("Long 1", 1L, "08 01"),
    vector("Long -1", -1L, s"08 $minusOne32"),
    vector("Long max", Long.MaxValue, "08 ff ff ff ff ff ff ff ff 7f"),
    vector("Long min", Long.MinValue, "08 80 80 80 80 80 80 80 80 80 01"),
    vector("Float 0.0", 0.0f, ""),
    vector("Float -0.0", -0.0f, "0d 00 00 00 80"),
    vector("Float 1.0", 1.0f, "0d 00 00 80 3f"),
    vector("Float -1.5", -1.5f, "0d 00 00 c0 bf"),
    vector("Float max", Float.MaxValue, "0d ff ff 7f 7f"),
    vector("Float min positive", Float.MinPositiveValue, "0d 01 00 00 00"),
    vector("Float +Infinity", Float.PositiveInfinity, "0d 00 00 80 7f"),
    vector("Float -Infinity", Float.NegativeInfinity, "0d 00 00 80 ff"),
    vector("Float NaN", Float.NaN, "0d 00 00 c0 7f"),
    vector("Double 0.0", 0.0, ""),
    vector("Double -0.0", -0.0, "09 00 00 00 00 00 00 00 80"),
    vector("Double 1.0", 1.0, "09 00 00 00 00 00 00 f0 3f"),
    vector("Double -2.5", -2.5, "09 00 00 00 00 00 00 04 c0"),
    vector("Double max", Double.MaxValue, "09 ff ff ff ff ff ff ef 7f"),
    vector("Double min positive", Double.MinPositiveValue, "09 01 00 00 00 00 00 00 00"),
    vector("Double +Infinity", Double.PositiveInfinity, "09 00 00 00 00 00 00 f0 7f"),
    vector("Double -Infinity", Double.NegativeInfinity, "09 00 00 00 00 00 00 f0 ff"),
    vector("Double NaN", Double.NaN, "09 00 00 00 00 00 00 f8 7f"),
    vector("Char 0", '\u0000', ""),
    vector("Char A", 'A', "08 41"),
    vector("Char e acute", '\u00e9', "08 e9 01"),
    vector("Char max", '\uffff', "08 ff ff 03"),
    vector("Char lone surrogate", '\ud800', "08 80 b0 03"),
    vector("String empty", "", ""),
    vector("String a", "a", "0a 01 61"),
    vector("String two-byte", "h\u00e9llo", "0a 06 68 c3 a9 6c 6c 6f"),
    vector("String three-byte", "\u20ac", "0a 03 e2 82 ac"),
    vector("String four-byte", "\ud83d\ude00", "0a 04 f0 9f 98 80"),
    lossy("String lone high surrogate", "a\ud800b", "0a 03 61 3f 62", "a?b"),
    lossy("String lone low surrogate", "\udc00", "0a 01 3f", "?"),
    vector("BigInt 0", BigInt(0), "0a 01 30"),
    vector("BigInt -42", BigInt(-42), "0a 03 2d 34 32"),
    vector(
      "BigInt 20 digits",
      BigInt("12345678901234567890"),
      "0a 14 31 32 33 34 35 36 37 38 39 30 31 32 33 34 35 36 37 38 39 30"
    ),
    vector("BigDecimal 0", BigDecimal(0), "0a 01 30"),
    vector("BigDecimal -1.50", BigDecimal("-1.50"), "0a 05 2d 31 2e 35 30"),
    vector("BigDecimal 1E+10", BigDecimal("1E+10"), "0a 05 31 45 2b 31 30"),
    vector("DayOfWeek MONDAY", DayOfWeek.MONDAY, "08 01"),
    vector("DayOfWeek SUNDAY", DayOfWeek.SUNDAY, "08 07"),
    vector("Month JANUARY", Month.JANUARY, "08 01"),
    vector("Month DECEMBER", Month.DECEMBER, "08 0c"),
    vector("Year 0", Year.of(0), ""),
    vector("Year 2024", Year.of(2024), "08 e8 0f"),
    vector("Year -1", Year.of(-1), s"08 $minusOne32"),
    vector("Year max", Year.of(Year.MAX_VALUE), "08 ff 93 eb dc 03"),
    vector("Year min", Year.of(Year.MIN_VALUE), "08 81 ec 94 a3 fc ff ff ff ff 01"),
    vector("ZoneOffset UTC", ZoneOffset.UTC, ""),
    vector("ZoneOffset +01:00", ZoneOffset.ofHours(1), "08 90 1c"),
    vector("ZoneOffset +18:00", ZoneOffset.ofHours(18), "08 a0 fa 03"),
    vector("ZoneOffset -18:00", ZoneOffset.ofHours(-18), "08 e0 85 fc ff ff ff ff ff ff 01"),
    vector("LocalDate", LocalDate.of(2024, 2, 29), "0a 0a 32 30 32 34 2d 30 32 2d 32 39"),
    vector(
      "LocalDateTime",
      LocalDateTime.of(2024, 2, 29, 10, 15, 30),
      "0a 13 32 30 32 34 2d 30 32 2d 32 39 54 31 30 3a 31 35 3a 33 30"
    ),
    vector("LocalTime", LocalTime.of(10, 15, 30), "0a 08 31 30 3a 31 35 3a 33 30"),
    vector(
      "OffsetDateTime",
      OffsetDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneOffset.ofHours(1)),
      "0a 19 32 30 32 34 2d 30 32 2d 32 39 54 31 30 3a 31 35 3a 33 30 2b 30 31 3a 30 30"
    ),
    vector(
      "OffsetTime",
      OffsetTime.of(10, 15, 30, 0, ZoneOffset.ofHours(-5)),
      "0a 0e 31 30 3a 31 35 3a 33 30 2d 30 35 3a 30 30"
    ),
    vector(
      "ZonedDateTime",
      ZonedDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneId.of("Europe/Paris")),
      "0a 27 32 30 32 34 2d 30 32 2d 32 39 54 31 30 3a 31 35 3a 33 30 2b 30 31 3a 30 30 5b 45 75 72 6f 70 65 2f 50 61 72 69 73 5d"
    ),
    vector("MonthDay", MonthDay.of(12, 3), "0a 07 2d 2d 31 32 2d 30 33"),
    vector("Period", Period.of(1, 2, 3), "0a 07 50 31 59 32 4d 33 44"),
    vector("Period zero", Period.ZERO, "0a 03 50 30 44"),
    vector("YearMonth", YearMonth.of(2024, 2), "0a 07 32 30 32 34 2d 30 32"),
    vector("ZoneId", ZoneId.of("Europe/Paris"), "0a 0c 45 75 72 6f 70 65 2f 50 61 72 69 73"),
    vector("Currency", Currency.getInstance("EUR"), "0a 03 45 55 52"),
    vector(
      "UUID",
      UUID.fromString("123e4567-e89b-12d3-a456-426614174000"),
      "0a 24 31 32 33 65 34 35 36 37 2d 65 38 39 62 2d 31 32 64 33 2d 61 34 35 36 2d 34 32 36 36 31 34 31 37 34 30 30 30"
    ),
    vector("Instant EPOCH", Instant.EPOCH, "0a 00"),
    vector("Instant", Instant.ofEpochSecond(1700000000L, 5L), "0a 08 08 80 e2 cf aa 06 10 05"),
    vector(
      "Instant before the epoch",
      Instant.ofEpochSecond(-1L, 999999999L),
      s"0a 11 08 $minusOne32 10 ff 93 eb dc 03"
    ),
    vector("Duration ZERO", Duration.ZERO, "0a 00"),
    vector("Duration 5s", Duration.ofSeconds(5L), "0a 02 08 05"),
    vector("Duration 1s 1ns", Duration.ofSeconds(1L, 1L), "0a 04 08 01 10 01"),
    vector("Duration -5s", Duration.ofSeconds(-5L), "0a 0b 08 fb ff ff ff ff ff ff ff ff 01"),
    vector("Duration -0.5s", Duration.ofSeconds(-1L, 500000000L), "0a 0b 10 80 b6 ca 91 fe ff ff ff ff 01"),
    vector("Duration -1.000000001s", Duration.ofSeconds(-2L, 999999999L), s"0a 16 08 $minusOne32 10 $minusOne32")
  )

  val records: List[GoldenVector[?]] = List(
    vector("Point(1, 2)", Point(1, 2), "08 01 10 02"),
    vector("Point(0, 0)", Point(0, 0), ""),
    vector("Point(-1, 150)", Point(-1, 150), s"08 $minusOne32 10 96 01"),
    vector("Line", Line(Point(1, 2), Point(0, 0), "a"), "0a 04 08 01 10 02 12 00 1a 01 61"),
    vector(
      "Drawing",
      Drawing("d", Line(Point(3, 4), Point(5, 6), ""), 7L),
      "0a 01 64 12 0c 0a 04 08 03 10 04 12 04 08 05 10 06 18 07"
    ),
    vector("Event at zero", Event(Instant.EPOCH, Duration.ZERO, ()), "0a 00 12 00 1a 00"),
    vector(
      "Event",
      Event(Instant.ofEpochSecond(1700000000L, 5L), Duration.ofSeconds(-1L, 500000000L), ()),
      "0a 08 08 80 e2 cf aa 06 10 05 12 0b 10 80 b6 ca 91 fe ff ff ff ff 01 1a 00"
    ),
    vector("Renumbered", Renumbered(5, "x"), "0a 01 78 18 05"),
    vector(
      "Mixed",
      Mixed(true, 'z', "hi", 0.5, -2L, UUID.fromString("00000000-0000-0001-0000-000000000002")),
      "08 01 10 7a 1a 02 68 69 21 00 00 00 00 00 00 e0 3f 28 fe ff ff ff ff ff ff ff ff 01 " +
        "32 24 30 30 30 30 30 30 30 30 2d 30 30 30 30 2d 30 30 30 31 2d 30 30 30 30 2d 30 30 30 30 30 30 30 30 30 30 30 32"
    ),
    vector(
      "Mixed at zero",
      Mixed(false, '\u0000', "", 0.0, 0L, UUID.fromString("00000000-0000-0000-0000-000000000000")),
      "32 24 30 30 30 30 30 30 30 30 2d 30 30 30 30 2d 30 30 30 30 2d 30 30 30 30 2d 30 30 30 30 30 30 30 30 30 30 30 30"
    )
  )

  /**
   * 0, 1, -1, min and max in an `IntField` written with `codec`; `hexes` are
   * their bytes, in that order.
   */
  private[this] def intEncoding(name: String, codec: ProtobufCodec[Int], hexes: List[String]): List[GoldenVector[?]] = {
    val fieldCodec = IntField.schema.derive(ProtobufCodecDeriver.withInstance[Int](codec))
    List(0, 1, -1, Int.MinValue, Int.MaxValue).zip(hexes).map { case (value, hex) =>
      GoldenVector(s"$name field $value", IntField(value), fieldCodec, hex, IntField(value))
    }
  }

  /**
   * 0, 1, -1, min and max in a `LongField` written with `codec`; `hexes` are
   * their bytes, in that order.
   */
  private[this] def longEncoding(
    name: String,
    codec: ProtobufCodec[Long],
    hexes: List[String]
  ): List[GoldenVector[?]] = {
    val fieldCodec = LongField.schema.derive(ProtobufCodecDeriver.withInstance[Long](codec))
    List(0L, 1L, -1L, Long.MinValue, Long.MaxValue).zip(hexes).map { case (value, hex) =>
      GoldenVector(s"$name field $value", LongField(value), fieldCodec, hex, LongField(value))
    }
  }

  val integerEncodings: List[GoldenVector[?]] =
    intEncoding(
      "int32",
      ProtobufCodec.int32Codec,
      List("", "08 01", s"08 $minusOne32", "08 80 80 80 80 f8 ff ff ff ff 01", "08 ff ff ff ff 07")
    ) ++ intEncoding(
      "sint32",
      ProtobufCodec.sint32Codec,
      List("", "08 02", "08 01", "08 ff ff ff ff 0f", "08 fe ff ff ff 0f")
    ) ++ intEncoding(
      "uint32",
      ProtobufCodec.uint32Codec,
      List("", "08 01", "08 ff ff ff ff 0f", "08 80 80 80 80 08", "08 ff ff ff ff 07")
    ) ++ intEncoding(
      "fixed32",
      ProtobufCodec.fixed32Codec,
      List("", "0d 01 00 00 00", "0d ff ff ff ff", "0d 00 00 00 80", "0d ff ff ff 7f")
    ) ++ intEncoding(
      "sfixed32",
      ProtobufCodec.sfixed32Codec,
      List("", "0d 01 00 00 00", "0d ff ff ff ff", "0d 00 00 00 80", "0d ff ff ff 7f")
    ) ++ longEncoding(
      "int64",
      ProtobufCodec.int64Codec,
      List("", "08 01", s"08 $minusOne32", "08 80 80 80 80 80 80 80 80 80 01", "08 ff ff ff ff ff ff ff ff 7f")
    ) ++ longEncoding(
      "sint64",
      ProtobufCodec.sint64Codec,
      List("", "08 02", "08 01", s"08 $minusOne32", "08 fe ff ff ff ff ff ff ff ff 01")
    ) ++ longEncoding(
      "uint64",
      ProtobufCodec.uint64Codec,
      List("", "08 01", s"08 $minusOne32", "08 80 80 80 80 80 80 80 80 80 01", "08 ff ff ff ff ff ff ff ff 7f")
    ) ++ longEncoding(
      "fixed64",
      ProtobufCodec.fixed64Codec,
      List(
        "",
        "09 01 00 00 00 00 00 00 00",
        "09 ff ff ff ff ff ff ff ff",
        "09 00 00 00 00 00 00 00 80",
        "09 ff ff ff ff ff ff ff 7f"
      )
    ) ++ longEncoding(
      "sfixed64",
      ProtobufCodec.sfixed64Codec,
      List(
        "",
        "09 01 00 00 00 00 00 00 00",
        "09 ff ff ff ff ff ff ff ff",
        "09 00 00 00 00 00 00 00 80",
        "09 ff ff ff ff ff ff ff 7f"
      )
    )

  /** The ten integer codecs at the top level, where each is a root wrapper. */
  val integerRoots: List[GoldenVector[?]] = List(
    GoldenVector("int32 root 5", 5, ProtobufCodec.int32Codec, "08 05", 5),
    GoldenVector("int32 root -1", -1, ProtobufCodec.int32Codec, s"08 $minusOne32", -1),
    GoldenVector("sint32 root -1", -1, ProtobufCodec.sint32Codec, "08 01", -1),
    GoldenVector("uint32 root -1", -1, ProtobufCodec.uint32Codec, "08 ff ff ff ff 0f", -1),
    GoldenVector("fixed32 root -1", -1, ProtobufCodec.fixed32Codec, "0d ff ff ff ff", -1),
    GoldenVector("sfixed32 root -1", -1, ProtobufCodec.sfixed32Codec, "0d ff ff ff ff", -1),
    GoldenVector("int64 root -1", -1L, ProtobufCodec.int64Codec, s"08 $minusOne32", -1L),
    GoldenVector("sint64 root -1", -1L, ProtobufCodec.sint64Codec, "08 01", -1L),
    GoldenVector("uint64 root -1", -1L, ProtobufCodec.uint64Codec, s"08 $minusOne32", -1L),
    GoldenVector("fixed64 root -1", -1L, ProtobufCodec.fixed64Codec, "09 ff ff ff ff ff ff ff ff", -1L),
    GoldenVector("sfixed64 root -1", -1L, ProtobufCodec.sfixed64Codec, "09 ff ff ff ff ff ff ff ff", -1L)
  )

  /** Options and maybes: `None` is left out and `Some(0)` is written. */
  val options: List[GoldenVector[?]] = List(
    vector("Optionals all None", Optionals(None, None, None), ""),
    vector("Optionals Some of zero", Optionals(Some(0), Some(""), Some(Point(0, 0))), "08 00 12 00 1a 00"),
    vector(
      "Optionals Some",
      Optionals(Some(-1), Some("a"), Some(Point(1, 2))),
      s"08 $minusOne32 12 01 61 1a 04 08 01 10 02"
    ),
    vector("Option[Int] root None", Option.empty[Int], ""),
    vector("Option[Int] root Some(0)", Some(0): Option[Int], "08 00"),
    vector("Option[Int] root Some(150)", Some(150): Option[Int], "08 96 01"),
    vector("Option[String] root Some empty", Some(""): Option[String], "0a 00"),
    vector("Maybes absent", Maybes(Maybe.absent, Maybe.absent), ""),
    vector("Maybes present zero", Maybes(Maybe.present(0), Maybe.present("")), "08 00 12 00"),
    vector("Maybes present", Maybes(Maybe.present(7), Maybe.present("b")), "08 07 12 01 62")
  )

  /** Repeated fields, packed for scalars, and `bytes`. */
  val collections: List[GoldenVector[?]] = List(
    vector("Repeated empty", Repeated(Nil, Vector.empty, Array.empty, Nil), ""),
    vector(
      "Repeated",
      Repeated(List(1, 150, -1), Vector(1.0), Array(true, false), List("a", "")),
      s"0a 0d 01 96 01 $minusOne32 12 08 00 00 00 00 00 00 f0 3f 1a 02 01 00 22 01 61 22 00"
    ),
    vector("List[Int] root", List(0, 1), "0a 02 00 01"),
    vector("Blobs empty", Blobs(Chunk.empty, Array.empty), ""),
    vector("Blobs", Blobs(Chunk[Byte](1, 2, 3), Array[Byte](-1)), "0a 03 01 02 03 12 01 ff"),
    vector("Chunk[Byte] root", Chunk[Byte](0x61), "0a 01 61"),
    vector("Chunk[Byte] root empty", Chunk.empty[Byte], "")
  )

  /**
   * `map<>` fields, whose entries write zero keys and values, and declared
   * entries, which do not.
   */
  val maps: List[GoldenVector[?]] = List(
    vector("StringMap", StringMap(Map("a" -> 1)), "0a 05 0a 01 61 10 01"),
    vector("StringMap zero value", StringMap(Map("a" -> 0)), "0a 05 0a 01 61 10 00"),
    vector("StringMap zero key and value", StringMap(Map("" -> 0)), "0a 04 0a 00 10 00"),
    vector("StringMap empty", StringMap(Map.empty), ""),
    vector("DoubleMap zero key and value", DoubleMap(Map(0.0 -> "")), "0a 00"),
    vector("DoubleMap", DoubleMap(Map(1.5 -> "a")), "0a 0c 09 00 00 00 00 00 00 f8 3f 12 01 61"),
    vector("DoubleMap -0.0 key", DoubleMap(Map(-0.0 -> "x")), "0a 0c 09 00 00 00 00 00 00 00 80 12 01 78"),
    vector("PointMap zero", PointMap(Map(Point(0, 0) -> 0)), "0a 02 0a 00"),
    vector("PointMap", PointMap(Map(Point(1, 0) -> 2)), "0a 06 0a 02 08 01 10 02"),
    vector("Map[String, Int] root", Map("k" -> 1), "0a 05 0a 01 6b 10 01")
  )

  /**
   * Enums, flattened, with the negative numbers of review NIT 2 written as
   * 10-byte `int32` varints.
   */
  val enums: List[GoldenVector[?]] = List(
    vector("Color root Red", Color.Red, ""),
    vector("Color root Green", Color.Green, "08 01"),
    vector("Color root Blue", Color.Blue, "08 02"),
    vector("Paint default", Paint(Color.Red, Nil), ""),
    vector("Paint", Paint(Color.Blue, List(Color.Red, Color.Blue, Color.Green)), "08 02 12 03 00 02 01"),
    vector("Tone root Red", Tone.Red: Tone, ""),
    vector("Tone root Orange", Tone.Orange: Tone, "08 01"),
    vector("Tone root Blue", Tone.Blue: Tone, "08 02"),
    vector("Op root Minus", Op.Minus, ""),
    vector("Op root +", Op.`+`, "08 ff ff ff ff ff ff ff ff ff 01"),
    vector("Op root -", Op.`-`, "08 80 80 80 80 f8 ff ff ff ff 01"),
    vector(
      "Ops packed",
      Ops(List(Op.Minus, Op.`+`, Op.`-`)),
      "0a 15 00 ff ff ff ff ff ff ff ff ff 01 80 80 80 80 f8 ff ff ff ff 01"
    )
  )

  /** The value wrappers of 4.8 and newtypes. */
  val wrappers: List[GoldenVector[?]] = List(
    vector("OptOpt None", OptOpt(None), ""),
    vector("OptOpt Some(None)", OptOpt(Some(None)), "0a 00"),
    vector("OptOpt Some(Some(0))", OptOpt(Some(Some(0))), "0a 02 08 00"),
    vector("OptList Some(Nil)", OptList(Some(Nil)), "0a 00"),
    vector("OptList Some", OptList(Some(List(1, 2))), "0a 04 0a 02 01 02"),
    vector("ListOpt", ListOpt(List(Some(1), None, Some(0))), "0a 02 08 01 0a 00 0a 02 08 00"),
    vector("ListList", ListList(List(List(1), Nil)), "0a 03 0a 01 01 0a 00"),
    vector("ListOfMaps", ListOfMaps(List(Map("a" -> 1))), "0a 07 0a 05 0a 01 61 10 01"),
    vector("MapList", MapList(Map("a" -> List(1))), "0a 08 0a 01 61 12 03 0a 01 01"),
    vector("MapList empty value", MapList(Map("a" -> Nil)), "0a 05 0a 01 61 12 00"),
    vector("EitherOpt Left(None)", EitherOpt(Left(None)), "0a 02 0a 00"),
    vector("EitherOpt Left(Some(1))", EitherOpt(Left(Some(1))), "0a 04 0a 02 08 01"),
    vector("EitherOpt Right", EitherOpt(Right("")), "0a 02 12 00"),
    vector("Option[Option[Int]] root Some(None)", Some(None): Option[Option[Int]], "0a 00"),
    vector("Option[Option[Int]] root Some(Some(3))", Some(Some(3)): Option[Option[Int]], "0a 02 08 03"),
    vector("Person default", Person(Age(0), Nil, None), ""),
    vector("Person", Person(Age(30), List(Age(1), Age(0)), Some(Age(0))), "08 1e 12 02 01 00 18 00"),
    vector("Age root", Age(5), "08 05")
  )

  /** Recursive records and variants. */
  val recursion: List[GoldenVector[?]] = List(
    vector("Node leaf", Node(None), ""),
    vector("Node depth 1", Node(Some(Node(None))), "0a 00"),
    vector("Node depth 2", Node(Some(Node(Some(Node(None))))), "0a 02 0a 00"),
    vector("Tree", Tree(1, List(Tree(2, Nil), Tree(0, Nil))), "08 01 12 02 08 02 12 00"),
    vector("Expr", Expr.Add(Expr.Lit(1), Expr.Lit(2)): Expr, "12 0c 0a 04 0a 02 08 01 12 04 0a 02 08 02")
  )

  /** `oneof` members, written at zero (4.7). */
  val oneofs: List[GoldenVector[?]] = List(
    vector("Either Left(0)", Left(0): Either[Int, String], "08 00"),
    vector("Either Right empty", Right(""): Either[Int, String], "12 00"),
    vector("Either Left(5)", Left(5): Either[Int, String], "08 05"),
    GoldenVector[Int | String]("union 0", 0, ProtobufTestUtils.codecOf(using unionSchema), "10 00", 0),
    GoldenVector[Int | String]("union empty", "", ProtobufTestUtils.codecOf(using unionSchema), "0a 00", ""),
    vector("Shape.A", Shape.A: Shape, "10 00"),
    vector("Shape.B", Shape.B: Shape, "10 01"),
    vector("Shape.Circle(0)", Shape.Circle(0.0): Shape, "0a 00")
  )

  /**
   * `tag`, the length of `body` and `body`, for a body of fewer than 128 bytes.
   */
  private[this] def lengthDelimited(tag: String, body: String): String =
    f"$tag ${ProtobufTestUtils.fromHex(body).length}%02x $body".trim

  private[this] val intEncodings: List[(String, ProtobufCodec[Int], String, List[String])] = List(
    (
      "int32",
      ProtobufCodec.int32Codec,
      "08",
      List("00", "01", minusOne32, "80 80 80 80 f8 ff ff ff ff 01", "ff ff ff ff 07")
    ),
    ("sint32", ProtobufCodec.sint32Codec, "08", List("00", "02", "01", "ff ff ff ff 0f", "fe ff ff ff 0f")),
    ("uint32", ProtobufCodec.uint32Codec, "08", List("00", "01", "ff ff ff ff 0f", "80 80 80 80 08", "ff ff ff ff 07")),
    (
      "fixed32",
      ProtobufCodec.fixed32Codec,
      "0d",
      List("00 00 00 00", "01 00 00 00", "ff ff ff ff", "00 00 00 80", "ff ff ff 7f")
    ),
    (
      "sfixed32",
      ProtobufCodec.sfixed32Codec,
      "0d",
      List("00 00 00 00", "01 00 00 00", "ff ff ff ff", "00 00 00 80", "ff ff ff 7f")
    )
  )

  private[this] val longEncodings: List[(String, ProtobufCodec[Long], String, List[String])] = List(
    ("int64", ProtobufCodec.int64Codec, "08", List("00", "01", minusOne32, s"${"80 " * 9}01", s"${"ff " * 8}7f")),
    ("sint64", ProtobufCodec.sint64Codec, "08", List("00", "02", "01", minusOne32, s"fe ${"ff " * 8}01")),
    ("uint64", ProtobufCodec.uint64Codec, "08", List("00", "01", minusOne32, s"${"80 " * 9}01", s"${"ff " * 8}7f")),
    (
      "fixed64",
      ProtobufCodec.fixed64Codec,
      "09",
      List("00 " * 8, s"01 ${"00 " * 7}", "ff " * 8, s"${"00 " * 7}80", s"${"ff " * 7}7f")
    ),
    (
      "sfixed64",
      ProtobufCodec.sfixed64Codec,
      "09",
      List("00 " * 8, s"01 ${"00 " * 7}", "ff " * 8, s"${"00 " * 7}80", s"${"ff " * 7}7f")
    )
  )

  /**
   * Each of the ten integer encodings as a packed repeated element, holding 0,
   * 1, -1, min and max.
   */
  val integerElements: List[GoldenVector[?]] =
    intEncodings.map { case (name, codec, _, values) =>
      GoldenVector(
        s"$name packed element",
        IntList(List(0, 1, -1, Int.MinValue, Int.MaxValue)),
        IntList.schema.derive(ProtobufCodecDeriver.withInstance[Int](codec)),
        lengthDelimited("0a", values.mkString(" ")),
        IntList(List(0, 1, -1, Int.MinValue, Int.MaxValue))
      )
    } ++ longEncodings.map { case (name, codec, _, values) =>
      GoldenVector(
        s"$name packed element",
        LongList(List(0L, 1L, -1L, Long.MinValue, Long.MaxValue)),
        LongList.schema.derive(ProtobufCodecDeriver.withInstance[Long](codec)),
        lengthDelimited("0a", values.mkString(" ")),
        LongList(List(0L, 1L, -1L, Long.MinValue, Long.MaxValue))
      )
    }

  /**
   * Each of the ten integer encodings as the key of a `map<K, string>` entry
   * with the value `"x"`, for the keys 0, 1, -1, min and max: the entry writes
   * its key also when it is 0.
   */
  val integerKeys: List[GoldenVector[?]] =
    intEncodings.flatMap { case (name, codec, keyTag, values) =>
      val mapCodec = IntKeyMap.schema.derive(ProtobufCodecDeriver.withInstance[Int](codec))
      List(0, 1, -1, Int.MinValue, Int.MaxValue).zip(values).map { case (key, keyHex) =>
        GoldenVector(
          s"$name map key $key",
          IntKeyMap(Map(key -> "x")),
          mapCodec,
          lengthDelimited("0a", s"$keyTag $keyHex 12 01 78"),
          IntKeyMap(Map(key -> "x"))
        )
      }
    } ++ longEncodings.flatMap { case (name, codec, keyTag, values) =>
      val mapCodec = LongKeyMap.schema.derive(ProtobufCodecDeriver.withInstance[Long](codec))
      List(0L, 1L, -1L, Long.MinValue, Long.MaxValue).zip(values).map { case (key, keyHex) =>
        GoldenVector(
          s"$name map key $key",
          LongKeyMap(Map(key -> "x")),
          mapCodec,
          lengthDelimited("0a", s"$keyTag $keyHex 12 01 78"),
          LongKeyMap(Map(key -> "x"))
        )
      }
    }

  private[this] def dynamic(name: String, value: DynamicValue, hex: String): GoldenVector[?] =
    vector[DynamicValue](name, value, hex)

  private[this] def primitive(value: PrimitiveValue): DynamicValue = DynamicValue.Primitive(value)

  private[this] def int(value: Int): DynamicValue = primitive(PrimitiveValue.Int(value))

  /**
   * The `DynamicValue` family (4.10): every member of the `oneof`, which is
   * written whatever its value (`Primitive(Int(0))` is `28 00`), records,
   * sequences and maps that keep their order and duplicates, and a
   * `DynamicValue` as a field, an optional, a repeated element, a `map<>` value
   * and a declared entry's key.
   */
  val dynamicValues: List[GoldenVector[?]] = List(
    dynamic("DynamicValue Unit", DynamicValue.unit, "0a 00"),
    dynamic("DynamicValue Boolean false", primitive(PrimitiveValue.Boolean(false)), "10 00"),
    dynamic("DynamicValue Boolean true", primitive(PrimitiveValue.Boolean(true)), "10 01"),
    dynamic("DynamicValue Byte 0", primitive(PrimitiveValue.Byte(0)), "18 00"),
    dynamic("DynamicValue Byte -1", primitive(PrimitiveValue.Byte(-1)), s"18 $minusOne32"),
    dynamic("DynamicValue Short 300", primitive(PrimitiveValue.Short(300)), "20 ac 02"),
    dynamic("DynamicValue Int 0", int(0), "28 00"),
    dynamic("DynamicValue Int 150", int(150), "28 96 01"),
    dynamic("DynamicValue Int -1", int(-1), s"28 $minusOne32"),
    dynamic("DynamicValue Long 0", primitive(PrimitiveValue.Long(0L)), "30 00"),
    dynamic("DynamicValue Long max", primitive(PrimitiveValue.Long(Long.MaxValue)), "30 ff ff ff ff ff ff ff ff 7f"),
    dynamic("DynamicValue Float 0.0", primitive(PrimitiveValue.Float(0.0f)), "3d 00 00 00 00"),
    dynamic("DynamicValue Float -1.5", primitive(PrimitiveValue.Float(-1.5f)), "3d 00 00 c0 bf"),
    dynamic("DynamicValue Double 0.0", primitive(PrimitiveValue.Double(0.0)), "41 00 00 00 00 00 00 00 00"),
    dynamic("DynamicValue Double -0.0", primitive(PrimitiveValue.Double(-0.0)), "41 00 00 00 00 00 00 00 80"),
    dynamic("DynamicValue Double NaN", primitive(PrimitiveValue.Double(Double.NaN)), "41 00 00 00 00 00 00 f8 7f"),
    dynamic("DynamicValue Char 0", primitive(PrimitiveValue.Char('\u0000')), "48 00"),
    dynamic("DynamicValue Char lone surrogate", primitive(PrimitiveValue.Char('\ud800')), "48 80 b0 03"),
    dynamic("DynamicValue String empty", primitive(PrimitiveValue.String("")), "52 00"),
    dynamic("DynamicValue String a", primitive(PrimitiveValue.String("a")), "52 01 61"),
    lossy[DynamicValue](
      "DynamicValue String lone surrogate",
      primitive(PrimitiveValue.String("\udc00")),
      "52 01 3f",
      primitive(PrimitiveValue.String("?"))
    ),
    dynamic("DynamicValue BigInt", primitive(PrimitiveValue.BigInt(BigInt(-42))), "5a 03 2d 34 32"),
    dynamic(
      "DynamicValue BigDecimal",
      primitive(PrimitiveValue.BigDecimal(BigDecimal("-1.50"))),
      "62 05 2d 31 2e 35 30"
    ),
    dynamic("DynamicValue DayOfWeek", primitive(PrimitiveValue.DayOfWeek(DayOfWeek.MONDAY)), "68 01"),
    dynamic("DynamicValue Duration ZERO", primitive(PrimitiveValue.Duration(Duration.ZERO)), "72 00"),
    dynamic(
      "DynamicValue Duration -0.5s",
      primitive(PrimitiveValue.Duration(Duration.ofSeconds(-1L, 500000000L))),
      "72 0b 10 80 b6 ca 91 fe ff ff ff ff 01"
    ),
    dynamic("DynamicValue Instant EPOCH", primitive(PrimitiveValue.Instant(Instant.EPOCH)), "7a 00"),
    dynamic(
      "DynamicValue Instant",
      primitive(PrimitiveValue.Instant(Instant.ofEpochSecond(1700000000L, 5L))),
      "7a 08 08 80 e2 cf aa 06 10 05"
    ),
    dynamic(
      "DynamicValue LocalDate",
      primitive(PrimitiveValue.LocalDate(LocalDate.of(2024, 2, 29))),
      "82 01 0a 32 30 32 34 2d 30 32 2d 32 39"
    ),
    dynamic(
      "DynamicValue LocalDateTime",
      primitive(PrimitiveValue.LocalDateTime(LocalDateTime.of(2024, 2, 29, 10, 15, 30))),
      "8a 01 13 32 30 32 34 2d 30 32 2d 32 39 54 31 30 3a 31 35 3a 33 30"
    ),
    dynamic(
      "DynamicValue LocalTime",
      primitive(PrimitiveValue.LocalTime(LocalTime.of(10, 15, 30))),
      "92 01 08 31 30 3a 31 35 3a 33 30"
    ),
    dynamic("DynamicValue Month", primitive(PrimitiveValue.Month(Month.DECEMBER)), "98 01 0c"),
    dynamic(
      "DynamicValue MonthDay",
      primitive(PrimitiveValue.MonthDay(MonthDay.of(12, 3))),
      "a2 01 07 2d 2d 31 32 2d 30 33"
    ),
    dynamic(
      "DynamicValue OffsetDateTime",
      primitive(PrimitiveValue.OffsetDateTime(OffsetDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneOffset.ofHours(1)))),
      "aa 01 19 32 30 32 34 2d 30 32 2d 32 39 54 31 30 3a 31 35 3a 33 30 2b 30 31 3a 30 30"
    ),
    dynamic(
      "DynamicValue OffsetTime",
      primitive(PrimitiveValue.OffsetTime(OffsetTime.of(10, 15, 30, 0, ZoneOffset.ofHours(-5)))),
      "b2 01 0e 31 30 3a 31 35 3a 33 30 2d 30 35 3a 30 30"
    ),
    dynamic(
      "DynamicValue Period",
      primitive(PrimitiveValue.Period(Period.of(1, 2, 3))),
      "ba 01 07 50 31 59 32 4d 33 44"
    ),
    dynamic("DynamicValue Year 0", primitive(PrimitiveValue.Year(Year.of(0))), "c0 01 00"),
    dynamic("DynamicValue Year 2024", primitive(PrimitiveValue.Year(Year.of(2024))), "c0 01 e8 0f"),
    dynamic(
      "DynamicValue YearMonth",
      primitive(PrimitiveValue.YearMonth(YearMonth.of(2024, 2))),
      "ca 01 07 32 30 32 34 2d 30 32"
    ),
    dynamic(
      "DynamicValue ZoneId",
      primitive(PrimitiveValue.ZoneId(ZoneId.of("Europe/Paris"))),
      "d2 01 0c 45 75 72 6f 70 65 2f 50 61 72 69 73"
    ),
    dynamic("DynamicValue ZoneOffset UTC", primitive(PrimitiveValue.ZoneOffset(ZoneOffset.UTC)), "d8 01 00"),
    dynamic(
      "DynamicValue ZoneOffset +01:00",
      primitive(PrimitiveValue.ZoneOffset(ZoneOffset.ofHours(1))),
      "d8 01 90 1c"
    ),
    dynamic(
      "DynamicValue ZonedDateTime",
      primitive(
        PrimitiveValue.ZonedDateTime(ZonedDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneId.of("Europe/Paris")))
      ),
      "e2 01 27 32 30 32 34 2d 30 32 2d 32 39 54 31 30 3a 31 35 3a 33 30 2b 30 31 3a 30 30 5b 45 75 72 6f 70 65 2f 50 61 72 69 73 5d"
    ),
    dynamic(
      "DynamicValue Currency",
      primitive(PrimitiveValue.Currency(Currency.getInstance("EUR"))),
      "ea 01 03 45 55 52"
    ),
    dynamic(
      "DynamicValue UUID",
      primitive(PrimitiveValue.UUID(UUID.fromString("123e4567-e89b-12d3-a456-426614174000"))),
      "f2 01 24 31 32 33 65 34 35 36 37 2d 65 38 39 62 2d 31 32 64 33 2d 61 34 35 36 2d 34 32 36 36 31 34 31 37 34 30 30 30"
    ),
    dynamic("DynamicValue Record empty", DynamicValue.Record.empty, "fa 01 00"),
    dynamic("DynamicValue Record", DynamicValue.Record("a" -> int(1)), "fa 01 09 0a 07 0a 01 61 12 02 28 01"),
    dynamic(
      "DynamicValue Record empty name",
      DynamicValue.Record("" -> DynamicValue.Null),
      "fa 01 07 0a 05 12 03 9a 02 00"
    ),
    dynamic(
      "DynamicValue Record order and duplicates",
      DynamicValue.Record("b" -> int(1), "a" -> int(2), "b" -> int(3)),
      "fa 01 1b 0a 07 0a 01 62 12 02 28 01 0a 07 0a 01 61 12 02 28 02 0a 07 0a 01 62 12 02 28 03"
    ),
    dynamic("DynamicValue Variant", DynamicValue.Variant("c", int(1)), "82 02 07 0a 01 63 12 02 28 01"),
    dynamic(
      "DynamicValue Variant empty case name",
      DynamicValue.Variant("", DynamicValue.Null),
      "82 02 05 12 03 9a 02 00"
    ),
    dynamic("DynamicValue Sequence empty", DynamicValue.Sequence.empty, "8a 02 00"),
    dynamic(
      "DynamicValue Sequence order and duplicates",
      DynamicValue.Sequence(int(1), primitive(PrimitiveValue.String("a")), int(1)),
      "8a 02 0d 0a 02 28 01 0a 03 52 01 61 0a 02 28 01"
    ),
    dynamic("DynamicValue Map empty", DynamicValue.Map.empty, "92 02 00"),
    dynamic(
      "DynamicValue Map",
      DynamicValue.Map(primitive(PrimitiveValue.String("k")) -> int(1)),
      "92 02 0b 0a 09 0a 03 52 01 6b 12 02 28 01"
    ),
    dynamic(
      "DynamicValue Map duplicate keys",
      DynamicValue.Map(int(1) -> DynamicValue.Null, int(1) -> DynamicValue.unit),
      "92 02 15 0a 09 0a 02 28 01 12 03 9a 02 00 0a 08 0a 02 28 01 12 02 0a 00"
    ),
    dynamic("DynamicValue Null", DynamicValue.Null, "9a 02 00"),
    dynamic(
      "DynamicValue nested",
      DynamicValue.Record(
        "xs" -> DynamicValue.Sequence(
          DynamicValue.Map(
            DynamicValue.Null -> DynamicValue.Variant("v", primitive(PrimitiveValue.Instant(Instant.EPOCH)))
          )
        )
      ),
      "fa 01 23 0a 21 0a 02 78 73 12 1b 8a 02 18 0a 16 92 02 13 0a 11 0a 03 9a 02 00 12 0a 82 02 07 0a 01 76 12 02 7a 00"
    ),
    vector("DynamicFields zero", DynamicFields(int(0), None, Nil, Map.empty, Map.empty), "0a 02 28 00"),
    vector(
      "DynamicFields",
      DynamicFields(
        DynamicValue.Null,
        Some(DynamicValue.unit),
        List(int(1), DynamicValue.Null),
        Map("k"    -> primitive(PrimitiveValue.Boolean(false))),
        Map(int(2) -> 3)
      ),
      "0a 03 9a 02 00 12 02 0a 00 1a 02 28 01 1a 03 9a 02 00 22 07 0a 01 6b 12 02 10 00 2a 06 0a 02 28 02 10 03"
    ),
    vector(
      "DynamicFields zero entry value",
      DynamicFields(int(0), None, Nil, Map.empty, Map(DynamicValue.Null -> 0)),
      "0a 02 28 00 2a 05 0a 03 9a 02 00"
    )
  )

  /** Every entry. */
  val all: List[GoldenVector[?]] =
    primitives ++ records ++ integerEncodings ++ integerRoots ++ options ++ collections ++ maps ++ enums ++
      wrappers ++ recursion ++ oneofs ++ integerElements ++ integerKeys ++ dynamicValues
}
