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

import zio.blocks.schema.{DynamicValue, Schema, SchemaBaseSpec}
import zio.blocks.schema.json.Json
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.typeid.TypeId
import zio.test._
import java.nio.charset.StandardCharsets.UTF_8
import java.time._
import java.util.{Currency, UUID}

object ProtobufDecodeErrorSpec extends SchemaBaseSpec {
  private[this] final val Owner = "zio.blocks.schema.protobuf.ProtobufDecodeErrorSpec"

  case class Narrows(b: Byte, s: Short, c: Char)
  object Narrows {
    implicit val schema: Schema[Narrows] = Schema.derived
  }

  enum Status derives Schema {
    case Active, Inactive
  }

  case class Account(status: Status)
  object Account {
    implicit val schema: Schema[Account] = Schema.derived
  }

  sealed trait Payment
  object Payment {
    case class Card(number: String) extends Payment
    case object Cash                extends Payment

    implicit val schema: Schema[Payment] = Schema.derived
  }

  case class Pay(method: Payment, result: Either[Int, String])
  object Pay {
    implicit val schema: Schema[Pay] = Schema.derived
  }

  case class ByPayment(m: Map[Payment, Int])
  object ByPayment {
    implicit val schema: Schema[ByPayment] = Schema.derived
  }

  case class ByResult(m: Map[Either[Int, String], Int])
  object ByResult {
    implicit val schema: Schema[ByResult] = Schema.derived
  }

  case class ById(m: Map[String, UUID])
  object ById {
    implicit val schema: Schema[ById] = Schema.derived
  }

  case class Payload(value: DynamicValue)
  object Payload {
    implicit val schema: Schema[Payload] = Schema.derived
  }

  case class Positive(n: Int)
  object Positive {
    def make(n: Int): Positive =
      if (n > 0) new Positive(n)
      else throw new IllegalArgumentException(s"$n is not positive")

    implicit val typeId: TypeId[Positive] = TypeId.of[Positive]
    implicit val schema: Schema[Positive] = Schema[Int].transform[Positive](make, _.n)
  }

  case class Limits(p: Positive, ps: List[Positive])
  object Limits {
    implicit val schema: Schema[Limits] = Schema.derived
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

  /**
   * A length-delimited field with the tag `tag` (hex) holding the UTF-8 bytes
   * of `s`.
   */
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
        decodeError[Values](
          "22 b4 02 " + "31 " * 308,
          "Expected a BigInt with at most 307 digits, got 308",
          ".bigInt"
        ) &&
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
      },
      test("the digit limits count non-ASCII digits, which BigInteger and BigDecimal parse") {
        val nine    = "ef bc 99 " // U+FF19 FULLWIDTH DIGIT NINE
        val message = "Expected a BigDecimal with at most 307 digits and a scale from -6177 to 6177"
        decodeError[BigInt]("0a b0 09 " + nine * 400, "Expected a BigInt with at most 307 digits, got 400", ".") &&
        decodeError[BigDecimal]("0a 9c 07 " + nine * 308, message, ".") &&
        decodeError[BigDecimal](string("0a", "1e\uff16\uff11\uff17\uff18"), message, ".") &&
        decodeError[Payload](
          "0a b3 09 5a b0 09 " + nine * 400,
          "Expected a BigInt with at most 307 digits, got 400",
          ".value"
        )
      }
    ),
    suite("structure")(
      test("a missing field without a zero value") {
        decodeError[Needs]("08 01", "Missing field number 2", ".") &&
        decodeError[Needs]("", "Missing field number 2", ".")
      },
      test("an unknown enum value") {
        decodeError[Status]("08 07", s"Unknown value 7 of enum $Owner.Status", ".") &&
        decodeError[Account]("08 02", s"Unknown value 2 of enum $Owner.Status", ".status")
      },
      test("a variant message with no case set") {
        decodeError[Payment]("", s"No case of $Owner.Payment is set", ".") &&
        decodeError[Payment]("18 01", s"No case of $Owner.Payment is set", ".") &&
        decodeError[Pay]("0a 00 12 02 08 00", s"No case of $Owner.Payment is set", ".method")
      },
      test("an Either message with no case set") {
        decodeError[Either[Int, String]]("", "No case of scala.util.Either is set", ".") &&
        decodeError[Pay]("0a 02 12 00 12 00", "No case of scala.util.Either is set", ".result")
      },
      test("a DynamicValue message with no case set, also inside another DynamicValue") {
        val message = "No case of zio.blocks.schema.DynamicValue is set"
        decodeError[DynamicValue]("", message, ".") &&
        decodeError[DynamicValue]("a0 02 01", message, ".") &&
        decodeError[Payload]("0a 00", message, ".value") &&
        decodeError[Payload]("0a 07 fa 01 04 0a 02 12 00", message, ".value")
      },
      test("a declared entry without its key, when the key has no zero value") {
        decodeError[ByPayment]("0a 02 10 05", "Missing field number 1", ".m.at(0)") &&
        decodeError[ByResult]("0a 04 0a 02 08 01 0a 02 10 05", "Missing field number 1", ".m.at(1)")
      },
      test("a map<> entry without its value, when the value has no zero value") {
        decodeError[ById]("0a 03 0a 01 61", "Missing field number 2", ".m.at(0)")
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
        passedThroughError[Instant]("0a 0a 08 ff ff ff ff ff ff ff ff 7f", ".")(
          Instant.ofEpochSecond(Long.MaxValue, 0L)
        )
      },
      test("Duration") {
        passedThroughError[Values]("a2 01 10 08 ff ff ff ff ff ff ff ff 7f 10 80 94 eb dc 03", ".duration")(
          Duration.ofSeconds(Long.MaxValue, 1000000000L)
        )
      },
      test("a newtype's wrap, at .wrapped") {
        passedThroughError[Limits]("08 fb ff ff ff ff ff ff ff ff 01", ".p.wrapped")(Positive.make(-5)) &&
        passedThroughError[Limits]("", ".p.wrapped")(Positive.make(0)) &&
        passedThroughError[Limits]("08 01 12 02 01 00", ".ps.at(1).wrapped")(Positive.make(0)) &&
        passedThroughError[Positive]("", ".wrapped")(Positive.make(0)) &&
        decodes("08 02 12 01 03", Limits(Positive(2), List(Positive(3))))
      },
      test("the helper fails when the call does not fail") {
        val result =
          passedThroughError[Values](string("0a", "xyz"), ".uuid")(
            UUID.fromString("00000000-0000-0000-0000-000000000001")
          )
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
