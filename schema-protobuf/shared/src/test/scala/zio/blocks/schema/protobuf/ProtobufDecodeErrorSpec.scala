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

import zio.blocks.schema.{Schema, SchemaBaseSpec}
import zio.blocks.schema.json.Json
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.test._
import java.nio.charset.StandardCharsets.UTF_8
import java.time._
import java.util.{Currency, UUID}

object ProtobufDecodeErrorSpec extends SchemaBaseSpec {
  case class Narrows(b: Byte, s: Short, c: Char)
  object Narrows {
    implicit val schema: Schema[Narrows] = Schema.derived
  }

  case class Needs(a: Int, id: UUID)
  object Needs {
    implicit val schema: Schema[Needs] = Schema.derived
  }

  case class Values(
    uuid: UUID,
    zoneId: ZoneId,
    currency: Currency,
    bigInt: BigInt,
    bigDecimal: BigDecimal,
    localDate: LocalDate,
    localDateTime: LocalDateTime,
    localTime: LocalTime,
    offsetDateTime: OffsetDateTime,
    offsetTime: OffsetTime,
    zonedDateTime: ZonedDateTime,
    monthDay: MonthDay,
    period: Period,
    yearMonth: YearMonth,
    dayOfWeek: DayOfWeek,
    month: Month,
    year: Year,
    zoneOffset: ZoneOffset,
    instant: Instant,
    duration: Duration
  )
  object Values {
    implicit val schema: Schema[Values] = Schema.derived
  }

  /** A length-delimited field with the tag `tag` (hex) holding the UTF-8 bytes of `s`. */
  private[this] def string(tag: String, s: String): String = {
    val bytes = s.getBytes(UTF_8)
    s"$tag ${toHex(varint(bytes.length))} ${toHex(bytes)}"
  }

  private[this] def varint(value: Int): Array[Byte] = {
    val out = new scala.collection.mutable.ArrayBuffer[Byte]
    var v   = value
    while ((v & ~0x7f) != 0) {
      out += ((v & 0x7f) | 0x80).toByte
      v >>>= 7
    }
    out += v.toByte
    out.toArray
  }

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufDecodeErrorSpec")(
    suite("values")(
      test("a Byte out of range") {
        decodeError[Byte]("08 ac 02", "Expected a value from -128 to 127, got 300", ".") &&
        decodeError[Narrows]("08 ff fe ff ff ff ff ff ff ff 01", "Expected a value from -128 to 127, got -129", ".b") &&
        decodeError[Narrows]("08 80 01", "Expected a value from -128 to 127, got 128", ".b")
      },
      test("a Short out of range") {
        decodeError[Short]("08 c0 b8 02", "Expected a value from -32768 to 32767, got 40000", ".") &&
        decodeError[Narrows](
          "10 ff ff fd ff ff ff ff ff ff 01",
          "Expected a value from -32768 to 32767, got -32769",
          ".s"
        )
      },
      test("a Byte or Short is truncated to 32 bits before the range check") {
        decodes("08 81 80 80 80 10 10 ff ff ff ff ff 01", Narrows(1, -1, '\u0000'))
      },
      test("a Char out of range, with the uint32 printed unsigned") {
        decodeError[Char]("08 f0 a2 04", "Expected a char code from 0 to 65535, got 70000", ".") &&
        decodeError[Char]("08 ff ff ff ff 0f", "Expected a char code from 0 to 65535, got 4294967295", ".") &&
        decodeError[Char]("08 80 80 04", "Expected a char code from 0 to 65535, got 65536", ".") &&
        decodeError[Narrows]("18 f0 a2 04", "Expected a char code from 0 to 65535, got 70000", ".c")
      },
      test("a BigInt with more than 307 digits") {
        val digits = "31 " * 400
        decodeError[BigInt]("0a 90 03 " + digits, "Expected a BigInt with at most 307 digits, got 400", ".") &&
        decodeError[Values]("22 b4 02 " + "31 " * 308, "Expected a BigInt with at most 307 digits, got 308", ".bigInt") &&
        decodes("0a b3 02 " + "31 " * 307, BigInt("1" * 307)) &&
        decodes("0a b4 02 2d " + "31 " * 307, BigInt("-" + "1" * 307))
      },
      test("a BigDecimal with more than 307 digits or a scale beyond 6177") {
        val message = "Expected a BigDecimal with at most 307 digits and a scale from -6177 to 6177"
        decodeError[BigDecimal]("0a b4 02 " + "31 " * 308, message, ".") &&
        decodeError[BigDecimal]("0a b5 02 " + "31 " * 154 + "2e " + "31 " * 154, message, ".") &&
        decodeError[BigDecimal](string("0a", "1E-6178"), message, ".") &&
        decodeError[BigDecimal](string("0a", "1E+6178"), message, ".") &&
        decodeError[BigDecimal](string("0a", "1.5e-6177"), message, ".") &&
        decodeError[BigDecimal](string("0a", "1e99999999999999999999"), message, ".") &&
        decodeError[Values](string("2a", "1E-6178"), message, ".bigDecimal") &&
        decodes(string("0a", "1E-6177"), BigDecimal("1E-6177")) &&
        decodes(string("0a", "1E+6177"), BigDecimal("1E+6177")) &&
        decodes(string("0a", "-1.5E+6178"), BigDecimal("-1.5E+6178")) &&
        decodes("0a b3 02 " + "31 " * 307, BigDecimal("1" * 307))
      }
    ),
    suite("structure")(
      test("a missing field without a zero value") {
        decodeError[Needs]("08 01", "Missing field number 2", ".") &&
        decodeError[Needs]("", "Missing field number 2", ".")
      }
    ),
    suite("passed through")(
      test("UUID") {
        passedThroughError[Values](string("0a", "xyz"), ".uuid")(UUID.fromString("xyz"))
      },
      test("ZoneId") {
        passedThroughError[Values](string("12", "Mars/Olympus"), ".zoneId")(ZoneId.of("Mars/Olympus"))
      },
      test("Currency") {
        passedThroughError[Values]("1a 03 41 42 43", ".currency")(Currency.getInstance("ABC"))
      },
      test("BigInt") {
        passedThroughError[Values](string("22", "1x"), ".bigInt")(BigInt("1x"))
      },
      test("BigDecimal") {
        passedThroughError[Values](string("2a", "1x"), ".bigDecimal")(BigDecimal("1x"))
      },
      test("LocalDate") {
        passedThroughError[Values](string("32", "2024-13-01"), ".localDate")(
          Json.localDateRawCodec.decodeUnsafe("2024-13-01")
        )
      },
      test("LocalDateTime") {
        passedThroughError[Values](string("3a", "2024-13-01T00:00:00"), ".localDateTime")(
          Json.localDateTimeRawCodec.decodeUnsafe("2024-13-01T00:00:00")
        )
      },
      test("LocalTime") {
        passedThroughError[Values](string("42", "25:00:00"), ".localTime")(
          Json.localTimeRawCodec.decodeUnsafe("25:00:00")
        )
      },
      test("OffsetDateTime") {
        passedThroughError[Values](string("4a", "2024-13-01T00:00:00Z"), ".offsetDateTime")(
          Json.offsetDateTimeRawCodec.decodeUnsafe("2024-13-01T00:00:00Z")
        )
      },
      test("OffsetTime") {
        passedThroughError[Values](string("52", "25:00:00Z"), ".offsetTime")(
          Json.offsetTimeRawCodec.decodeUnsafe("25:00:00Z")
        )
      },
      test("ZonedDateTime") {
        passedThroughError[Values](string("5a", "2024-13-01T00:00:00Z[UTC]"), ".zonedDateTime")(
          Json.zonedDateTimeRawCodec.decodeUnsafe("2024-13-01T00:00:00Z[UTC]")
        )
      },
      test("MonthDay") {
        passedThroughError[Values](string("62", "--13-01"), ".monthDay")(Json.monthDayRawCodec.decodeUnsafe("--13-01"))
      },
      test("Period") {
        passedThroughError[Values](string("6a", "P1X"), ".period")(Json.periodRawCodec.decodeUnsafe("P1X"))
      },
      test("YearMonth") {
        passedThroughError[Values](string("72", "2024-13"), ".yearMonth")(YearMonth.parse("2024-13"))
      },
      test("DayOfWeek") {
        passedThroughError[Values]("78 00", ".dayOfWeek")(DayOfWeek.of(0)) &&
        passedThroughError[Values]("78 08", ".dayOfWeek")(DayOfWeek.of(8)) &&
        passedThroughError[DayOfWeek]("08 08", ".")(DayOfWeek.of(8))
      },
      test("Month") {
        passedThroughError[Values]("80 01 0d", ".month")(Month.of(13))
      },
      test("Year") {
        passedThroughError[Values]("88 01 80 94 eb dc 03", ".year")(Year.of(1000000000))
      },
      test("ZoneOffset") {
        passedThroughError[Values]("90 01 a0 8d 06", ".zoneOffset")(ZoneOffset.ofTotalSeconds(100000))
      },
      test("Instant") {
        passedThroughError[Values]("9a 01 0a 08 ff ff ff ff ff ff ff ff 7f", ".instant")(
          Instant.ofEpochSecond(Long.MaxValue, 0L)
        ) &&
        passedThroughError[Instant]("0a 0a 08 ff ff ff ff ff ff ff ff 7f", ".")(Instant.ofEpochSecond(Long.MaxValue, 0L))
      },
      test("Duration") {
        passedThroughError[Values]("a2 01 10 08 ff ff ff ff ff ff ff ff 7f 10 80 94 eb dc 03", ".duration")(
          Duration.ofSeconds(Long.MaxValue, 1000000000L)
        )
      },
      test("the helper fails when the call does not fail") {
        val result =
          passedThroughError[Values](string("0a", "xyz"), ".uuid")(UUID.fromString("00000000-0000-0000-0000-000000000001"))
        assertTrue(result.isFailure, thrownMessage(UUID.fromString("00000000-0000-0000-0000-000000000000")) == None)
      },
      test("an exception without a message is reported by its class name") {
        assertTrue(
          thrownMessage(throw new IllegalStateException()) == Some("java.lang.IllegalStateException: (no message)"),
          ProtobufCodec.messageOf(new IllegalStateException()) == "java.lang.IllegalStateException: (no message)",
          ProtobufCodec.messageOf(new IllegalStateException("x")) == "x"
        )
      }
    )
  )
}
