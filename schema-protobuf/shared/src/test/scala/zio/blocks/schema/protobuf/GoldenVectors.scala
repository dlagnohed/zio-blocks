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

import zio.blocks.schema.{Modifier, Schema}
import java.time._
import java.util.{Currency, UUID}

/**
 * The golden vectors: values with the exact bytes the codec writes for them.
 * The JVM and JS runs check every entry (`GoldenVectorsSpec`), the `.proto`
 * tests compile each entry's `protoFile`, and the protobuf-java interop tests
 * replay every entry through Google's implementation. NaN payloads are not
 * here: Scala.js does not keep them (`JvmGoldenVectorsSpec`).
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

  /** 0, 1, -1, min and max in an `IntField` written with `codec`; `hexes` are their bytes, in that order. */
  private[this] def intEncoding(name: String, codec: ProtobufCodec[Int], hexes: List[String]): List[GoldenVector[?]] = {
    val fieldCodec = IntField.schema.derive(ProtobufCodecDeriver.withInstance[Int](codec))
    List(0, 1, -1, Int.MinValue, Int.MaxValue).zip(hexes).map { case (value, hex) =>
      GoldenVector(s"$name field $value", IntField(value), fieldCodec, hex, IntField(value))
    }
  }

  /** 0, 1, -1, min and max in a `LongField` written with `codec`; `hexes` are their bytes, in that order. */
  private[this] def longEncoding(name: String, codec: ProtobufCodec[Long], hexes: List[String]): List[GoldenVector[?]] = {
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

  /** Every entry. */
  val all: List[GoldenVector[?]] = primitives ++ records ++ integerEncodings ++ integerRoots
}
