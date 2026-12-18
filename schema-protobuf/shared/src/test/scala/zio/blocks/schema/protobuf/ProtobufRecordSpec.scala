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

import zio.durationInt
import zio.blocks.chunk.Chunk
import zio.blocks.maybe.Maybe
import zio.blocks.schema._
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.schema.protobuf.internal._
import zio.blocks.typeid.TypeId
import zio.test._
import java.nio.{BufferOverflowException, ByteBuffer, ReadOnlyBufferException}
import java.time._
import java.util.{Currency, UUID}

object ProtobufRecordSpec extends SchemaBaseSpec {
  case class Abc(a: Int, b: String, c: Long)
  object Abc {
    implicit val schema: Schema[Abc] = Schema.derived
  }

  case class Renumbered(
    @Modifier.config("protobuf.field-id", "10") a: Int,
    b: Int,
    @Modifier.config("protobuf.field-id", "3") c: Int
  )
  object Renumbered {
    implicit val schema: Schema[Renumbered] = Schema.derived
  }

  case class Annotated(
    @Modifier.config("protobuf.field-id", "4") a: Int,
    @Modifier.config("protobuf.other", "9") b: Int
  )
  object Annotated {
    implicit val schema: Schema[Annotated] = Schema.derived
  }

  @Modifier.config("protobuf.field-id", "9")
  case class Tagged(x: Int)
  object Tagged {
    implicit val schema: Schema[Tagged] = Schema.derived
  }

  case class UsesTagged(first: Int, tagged: Tagged)
  object UsesTagged {
    implicit val schema: Schema[UsesTagged] = Schema.derived
  }

  case class Point(x: Int, y: Int)
  object Point {
    implicit val schema: Schema[Point] = Schema.derived
  }

  case class Placed(point: Point, label: String)
  object Placed {
    implicit val schema: Schema[Placed] = Schema.derived
  }

  case class ZeroDefaults(
    n: Int = 5,
    s: String = "d",
    f: Double = 1.5,
    ok: Boolean = true,
    c: Char = 'c',
    y: Year = Year.of(7),
    z: ZoneOffset = ZoneOffset.ofHours(2)
  )
  object ZeroDefaults {
    implicit val schema: Schema[ZeroDefaults] = Schema.derived
  }

  case class MessageDefaults(
    point: Point = Point(3, 4),
    at: Instant = Instant.ofEpochSecond(42L),
    took: Duration = Duration.ofSeconds(9L),
    id: UUID = UUID.fromString("00000000-0000-0000-0000-000000000007"),
    day: DayOfWeek = DayOfWeek.FRIDAY,
    big: BigInt = BigInt(7),
    date: LocalDate = LocalDate.of(2024, 1, 2)
  )
  object MessageDefaults {
    implicit val schema: Schema[MessageDefaults] = Schema.derived
  }

  case class NoDefaults(point: Point, at: Instant, took: Duration, done: Unit)
  object NoDefaults {
    implicit val schema: Schema[NoDefaults] = Schema.derived
  }

  case class Needs(a: Int, id: UUID)
  object Needs {
    implicit val schema: Schema[Needs] = Schema.derived
  }

  case class HasNeeds(needs: Needs)
  object HasNeeds {
    implicit val schema: Schema[HasNeeds] = Schema.derived
  }

  case class Loop(id: Int, next: Loop)
  object Loop {
    implicit val schema: Schema[Loop] = Schema.derived
  }

  case class Leaf(v: Int)
  object Leaf {
    implicit val schema: Schema[Leaf] = Schema.derived
  }

  case class C(a: Leaf, b: Leaf, c: Leaf, d: Leaf)
  object C {
    implicit val schema: Schema[C] = Schema.derived
  }

  case class B(a: C, b: C, c: C, d: C)
  object B {
    implicit val schema: Schema[B] = Schema.derived
  }

  case class A(a: B, b: B, c: B, d: B)
  object A {
    implicit val schema: Schema[A] = Schema.derived
  }

  case class Delta(change: Long)
  object Delta {
    implicit val schema: Schema[Delta] = Schema.derived
  }

  case class Pair(left: Int, right: Int)
  object Pair extends CompanionOptics[Pair] {
    implicit val schema: Schema[Pair] = Schema.derived

    val left: Lens[Pair, Int] = $(_.left)
  }

  case class Sparse(
    @Modifier.config("protobuf.field-id", "1000") a: Int,
    b: Int,
    @Modifier.config("protobuf.field-id", "536870911") c: Int,
    @Modifier.config("protobuf.field-id", "20000") d: Int,
    @Modifier.config("protobuf.field-id", "18999") e: Int
  )
  object Sparse {
    implicit val schema: Schema[Sparse] = Schema.derived
  }

  case class Wide(
    f01: Int = 0,
    f02: Int = 0,
    f03: Int = 0,
    f04: Int = 0,
    f05: Int = 0,
    f06: Int = 0,
    f07: Int = 0,
    f08: Int = 0,
    f09: Int = 0,
    f10: Int = 0,
    f11: Int = 0,
    f12: Int = 0,
    f13: Int = 0,
    f14: Int = 0,
    f15: Int = 0,
    f16: Int = 0,
    f17: Int = 0,
    f18: Int = 0,
    f19: Int = 0,
    f20: Int = 0,
    f21: Int = 0,
    f22: Int = 0,
    f23: Int = 0,
    f24: Int = 0,
    f25: Int = 0,
    f26: Int = 0,
    f27: Int = 0,
    f28: Int = 0,
    f29: Int = 0,
    f30: Int = 0,
    f31: Int = 0,
    f32: Int = 0,
    f33: Int = 0,
    f34: Int = 0,
    f35: Int = 0,
    f36: Int = 0,
    f37: Int = 0,
    f38: Int = 0,
    f39: Int = 0,
    f40: Int = 0,
    f41: Int = 0,
    f42: Int = 0,
    f43: Int = 0,
    f44: Int = 0,
    f45: Int = 0,
    f46: Int = 0,
    f47: Int = 0,
    f48: Int = 0,
    f49: Int = 0,
    f50: Int = 0,
    f51: Int = 0,
    f52: Int = 0,
    f53: Int = 0,
    f54: Int = 0,
    f55: Int = 0,
    f56: Int = 0,
    f57: Int = 0,
    f58: Int = 0,
    f59: Int = 0,
    f60: Int = 0,
    f61: Int = 0,
    f62: Int = 0,
    f63: Int = 0,
    f64: Int = 0,
    f65: Int = 0,
    f66: Int = 0,
    f67: Int = 0,
    f68: Int = 0,
    f69: String = "",
    f70: UUID
  )
  object Wide {
    implicit val schema: Schema[Wide] = Schema.derived
  }

  case class Inner(x: Int, y: Int)
  object Inner {
    implicit val schema: Schema[Inner] = Schema.derived
  }

  case class Outer(inner: Inner, n: Int)
  object Outer {
    implicit val schema: Schema[Outer] = Schema.derived
  }

  case class Packed(typeUrl: String, n: Int)
  object Packed {
    implicit val schema: Schema[Packed] = Schema.derived
  }

  case class Opt(name: String, value: Packed)
  object Opt {
    implicit val schema: Schema[Opt] = Schema.derived
  }

  case class Reading(sensor: String, celsius: Double)
  object Reading {
    implicit val schema: Schema[Reading] = Schema.derived
  }

  case class Odd(
    `fooBar`: Int,
    `a b`: Int,
    `+`: Int,
    `1st`: Int,
    `\u00e9t\u00e9`: Int,
    `My_Field`: Int
  )
  object Odd {
    implicit val schema: Schema[Odd] = Schema.derived
  }

  case class Box[T](value: T)
  object Box {
    implicit val schema: Schema[Box[Int]] = Schema.derived
  }

  case class lower(x: Int)
  object lower {
    implicit val schema: Schema[lower] = Schema.derived
  }

  case class Absents(
    o: Option[Int],
    m: Maybe[String],
    xs: List[Int],
    b: Chunk[Byte],
    map: Map[String, Int],
    p: Option[Point],
    color: Color
  )
  object Absents {
    implicit val schema: Schema[Absents] = Schema.derived
  }

  case class NonSingularDefaults(
    o: Option[Int] = Some(3),
    xs: List[Int] = List(1),
    b: Chunk[Byte] = Chunk(1),
    map: Map[String, Int] = Map("a" -> 1),
    color: Color = Color.Blue
  )
  object NonSingularDefaults {
    implicit val schema: Schema[NonSingularDefaults] = Schema.derived
  }

  enum Color derives Schema {
    case Red, Blue
  }

  case class Scores(m: Map[String, List[Int]])
  object Scores {
    implicit val schema: Schema[Scores] = Schema.derived
  }

  case class Keyed(m: Map[Option[Int], String])
  object Keyed {
    implicit val schema: Schema[Keyed] = Schema.derived
  }

  sealed trait Payment
  object Payment {
    case class Card(number: String) extends Payment
    case object Cash                extends Payment

    implicit val schema: Schema[Payment] = Schema.derived
  }

  case class Pay(id: Int, method: Payment, result: Either[Int, String])
  object Pay {
    implicit val schema: Schema[Pay] = Schema.derived
  }

  case class PayWithDefaults(id: Int, method: Payment = Payment.Cash, result: Either[Int, String] = Left(1))
  object PayWithDefaults {
    implicit val schema: Schema[PayWithDefaults] = Schema.derived
  }

  /** `n` and `m` are `Int`s written as `optional int32`: -1 for `None`. */
  case class Counted(n: Int, m: Int)
  object Counted {
    implicit val schema: Schema[Counted] = {
      implicit val counted: Schema[Int] =
        Schema.optionInt.transform[Int](_.getOrElse(-1), n => if (n < 0) None else Some(n))(using TypeId.int)
      Schema.derived
    }
  }

  case class Batch(items: List[A])
  object Batch {
    implicit val schema: Schema[Batch] = Schema.derived
  }

  case class Label(point: Point)
  object Label {
    implicit val typeId: TypeId[Label] = TypeId.of[Label]
    implicit val schema: Schema[Label] = Schema[Point].transform[Label](Label(_), _.point)
  }

  case class Origin(point: Point)
  object Origin {
    def make(point: Point): Origin =
      if (point.x >= 0) new Origin(point)
      else throw new IllegalArgumentException(s"negative x: ${point.x}")

    implicit val typeId: TypeId[Origin] = TypeId.of[Origin]
    implicit val schema: Schema[Origin] = Schema[Point].transform[Origin](make, _.point)
  }

  case class Tag(payment: Payment)
  object Tag {
    implicit val typeId: TypeId[Tag] = TypeId.of[Tag]
    implicit val schema: Schema[Tag] = Schema[Payment].transform[Tag](Tag(_), _.payment)
  }

  case class Stamp(at: Instant)
  object Stamp {
    implicit val typeId: TypeId[Stamp] = TypeId.of[Stamp]
    implicit val schema: Schema[Stamp] = Schema[Instant].transform[Stamp](Stamp(_), _.at)
  }

  case class MaybePoint(point: Option[Point])
  object MaybePoint {
    implicit val typeId: TypeId[MaybePoint] = TypeId.of[MaybePoint]
    implicit val schema: Schema[MaybePoint] = Schema[Option[Point]].transform[MaybePoint](MaybePoint(_), _.point)
  }

  case class Ints(values: List[Int])
  object Ints {
    implicit val typeId: TypeId[Ints] = TypeId.of[Ints]
    implicit val schema: Schema[Ints] = Schema[List[Int]].transform[Ints](Ints(_), _.values)
  }

  case class Counts(counts: Map[String, Int])
  object Counts {
    implicit val typeId: TypeId[Counts] = TypeId.of[Counts]
    implicit val schema: Schema[Counts] = Schema[Map[String, Int]].transform[Counts](Counts(_), _.counts)
  }

  case class Hue(color: Color)
  object Hue {
    implicit val typeId: TypeId[Hue] = TypeId.of[Hue]
    implicit val schema: Schema[Hue] = Schema[Color].transform[Hue](Hue(_), _.color)
  }

  /** A list of `Int`s, each written as an `OptionIntValue`: -1 for `None`. */
  case class CountedList(xs: List[Int])
  object CountedList {
    implicit val schema: Schema[CountedList] = {
      implicit val counted: Schema[Int] =
        Schema.optionInt.transform[Int](_.getOrElse(-1), n => if (n < 0) None else Some(n))(using TypeId.int)
      Schema.derived
    }
  }

  case class NonEmpty(values: List[Int])
  object NonEmpty {
    def make(values: List[Int]): NonEmpty =
      if (values.nonEmpty) new NonEmpty(values)
      else throw new IllegalArgumentException("no values")

    implicit val typeId: TypeId[NonEmpty] = TypeId.of[NonEmpty]
    implicit val schema: Schema[NonEmpty] = Schema[List[Int]].transform[NonEmpty](make, _.values)
  }

  case class Newtypes(
    label: Label,
    origin: Origin,
    tag: Tag,
    stamp: Stamp,
    maybe: MaybePoint,
    ints: Ints,
    counts: Counts,
    hue: Hue,
    hues: List[Hue]
  )
  object Newtypes {
    implicit val schema: Schema[Newtypes] = Schema.derived
  }

  case class AllPrimitives(
    unit: Unit,
    boolean: Boolean,
    byte: Byte,
    short: Short,
    int: Int,
    long: Long,
    float: Float,
    double: Double,
    char: Char,
    string: String,
    bigInt: BigInt,
    bigDecimal: BigDecimal,
    dayOfWeek: DayOfWeek,
    duration: Duration,
    instant: Instant,
    localDate: LocalDate,
    localDateTime: LocalDateTime,
    localTime: LocalTime,
    month: Month,
    monthDay: MonthDay,
    offsetDateTime: OffsetDateTime,
    offsetTime: OffsetTime,
    period: Period,
    year: Year,
    yearMonth: YearMonth,
    zoneId: ZoneId,
    zoneOffset: ZoneOffset,
    zonedDateTime: ZonedDateTime,
    currency: Currency,
    uuid: UUID
  )
  object AllPrimitives {
    implicit val schema: Schema[AllPrimitives] = Schema.derived
  }

  private[this] val genFloat: Gen[Any, Float] = Gen.oneOf(
    Gen.float,
    Gen.int.map(java.lang.Float.intBitsToFloat).filter(!_.isNaN),
    Gen.elements(0.0f, -0.0f, Float.NaN, Float.PositiveInfinity, Float.NegativeInfinity, Float.MinPositiveValue)
  )

  private[this] val genDouble: Gen[Any, Double] = Gen.oneOf(
    Gen.double,
    Gen.long.map(java.lang.Double.longBitsToDouble).filter(!_.isNaN),
    Gen.elements(0.0, -0.0, Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity, Double.MinPositiveValue)
  )

  private[this] val genAllPrimitives: Gen[Any, AllPrimitives] = for {
    boolean        <- Gen.boolean
    byte           <- Gen.byte
    short          <- Gen.short
    int            <- Gen.int
    long           <- Gen.long
    float          <- genFloat
    double         <- genDouble
    char           <- Gen.char
    string         <- Gen.string
    bigInt         <- Gen.bigInt(BigInt("-" + "9" * 20), BigInt("9" * 20))
    bigDecimal     <- Gen.bigDecimal(BigDecimal("-" + "9" * 20), BigDecimal("9" * 20))
    dayOfWeek      <- JavaTimeGen.genDayOfWeek
    duration       <- JavaTimeGen.genDuration
    instant        <- JavaTimeGen.genInstant
    localDate      <- JavaTimeGen.genLocalDate
    localDateTime  <- JavaTimeGen.genLocalDateTime
    localTime      <- JavaTimeGen.genLocalTime
    month          <- JavaTimeGen.genMonth
    monthDay       <- JavaTimeGen.genMonthDay
    offsetDateTime <- JavaTimeGen.genOffsetDateTime
    offsetTime     <- JavaTimeGen.genOffsetTime
    period         <- JavaTimeGen.genPeriod
    year           <- JavaTimeGen.genYear
    yearMonth      <- JavaTimeGen.genYearMonth
    zoneId         <- JavaTimeGen.genZoneId
    zoneOffset     <- JavaTimeGen.genZoneOffset
    zonedDateTime  <- JavaTimeGen.genZonedDateTime
    currency       <- Gen.currency
    uuid           <- Gen.uuid
  } yield AllPrimitives(
    (),
    boolean,
    byte,
    short,
    int,
    long,
    float,
    double,
    char,
    string,
    bigInt,
    bigDecimal,
    dayOfWeek,
    duration,
    instant,
    localDate,
    localDateTime,
    localTime,
    month,
    monthDay,
    offsetDateTime,
    offsetTime,
    period,
    year,
    yearMonth,
    zoneId,
    zoneOffset,
    zonedDateTime,
    currency,
    uuid
  )

  private[this] val leaf = Leaf(0)
  private[this] val c0   = C(leaf, leaf, leaf, leaf)
  private[this] val b0   = B(c0, c0, c0, c0)
  private[this] val a0   = A(b0, b0, b0, b0)

  private[this] def recordCodec[T](codec: ProtobufCodec[T]): RecordCodec[T] = codec.asInstanceOf[RecordCodec[T]]

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufRecordSpec")(
    suite("public API")(
      test("Int and Long derive the predefined int32 and int64 codecs") {
        assertTrue(
          Schema[Int].derive(ProtobufFormat) eq ProtobufCodec.int32Codec,
          Schema[Long].derive(ProtobufFormat) eq ProtobufCodec.int64Codec,
          Schema[Int].derive(ProtobufCodecDeriver) eq ProtobufCodec.int32Codec,
          ProtobufFormat.mimeType == "application/protobuf",
          ProtobufFormat.deriver eq ProtobufCodecDeriver
        )
      },
      test("a primitive root is a root wrapper with one field, value = 1") {
        roundTrip(5, "08 05", ProtobufCodec.int32Codec) &&
        decodesTo(ProtobufCodec.int32Codec.decode(Array.emptyByteArray), 0) &&
        decodesTo(ProtobufCodec.int64Codec.decode(Array.emptyByteArray), 0L)
      },
      test("Schema#encode and Schema#decode use the format") {
        val buffer = ByteBuffer.allocate(16)
        Schema[Point].encode(ProtobufFormat)(buffer)(Point(1, 2))
        buffer.flip()
        val copy = ByteBuffer.wrap(java.util.Arrays.copyOf(buffer.array, buffer.limit()))
        assertTrue(
          buffer.limit() == 4,
          Schema[Point].decode(ProtobufFormat)(buffer) == Right(Point(1, 2)),
          Schema[Point].getInstance(ProtobufFormat).decode(copy) == Right(Point(1, 2))
        )
      },
      test("encode into a buffer that is too small throws and leaves the buffer unchanged") {
        val buffer = ByteBuffer.allocate(3)
        buffer.put(1: Byte)
        val result = scala.util.Try(codecOf[Point].encode(Point(1, 2), buffer))
        assertTrue(
          result.failed.toOption.exists(_.isInstanceOf[BufferOverflowException]),
          buffer.position() == 1,
          buffer.array.toList == List[Byte](1, 0, 0)
        )
      },
      test("encode into a read-only buffer throws") {
        val result = scala.util.Try(codecOf[Point].encode(Point(1, 2), ByteBuffer.allocate(8).asReadOnlyBuffer()))
        assertTrue(result.failed.toOption.exists(_.isInstanceOf[ReadOnlyBufferException]))
      },
      test("the Scaladoc examples give the results they show") {
        val reading      = codecOf[Reading]
        val bytes        = reading.encode(Reading("t1", 21.5))
        val greenhouse   = reading.encode(Reading("greenhouse-1", 21.5))
        val sint32Buffer = ByteBuffer.wrap(ProtobufCodec.sint32Codec.encode(-3))
        val sint32Result = ProtobufCodec.sint32Codec.decode(sint32Buffer)
        val fixed64      = ByteBuffer.allocate(16)
        ProtobufCodec.fixed64Codec.encode(42L, fixed64)
        val fixed64Position = fixed64.position()
        fixed64.flip()
        val zigZag = Delta.schema.derive(ProtobufCodecDeriver.withInstance[Long](ProtobufCodec.sint64Codec))
        val plain  = Delta.schema.derive(ProtobufFormat)
        assertTrue(
          reading.decode(bytes).toString == "Right(Reading(t1,21.5))",
          reading.decode(bytes.dropRight(1)).toString ==
            "Left(zio.blocks.schema.SchemaError: Unexpected end of input at: .celsius)",
          greenhouse.length == 23,
          reading.decode(greenhouse).toString == "Right(Reading(greenhouse-1,21.5))",
          ProtobufCodec.int32Codec.decode(Array[Byte](0x08, 0x05)).toString == "Right(5)",
          ProtobufCodec.int32Codec.decode(Array.emptyByteArray).toString == "Right(0)",
          ProtobufCodec.int32Codec.decode(Array[Byte](0x08)).toString ==
            "Left(zio.blocks.schema.SchemaError: Unexpected end of input at: .)",
          sint32Result.toString == "Right(-3)",
          sint32Buffer.position() == 0,
          toHex(ProtobufCodec.int32Codec.encode(150)) == "08 96 01",
          ProtobufCodec.int32Codec.encode(0).length == 0,
          fixed64Position == 9,
          ProtobufCodec.fixed64Codec.decode(fixed64).toString == "Right(42)",
          ProtobufCodec.int32Codec.encode(-1).length == 11,
          ProtobufCodec.sint32Codec.encode(-1).length == 2,
          zigZag.encode(Delta(-2)).length == 2,
          plain.encode(Delta(-2)).length == 11
        )
      }
    ),
    suite("field numbers")(
      test("fields are numbered from 1 in declaration order") {
        roundTrip(Abc(1, "x", 2L), "08 01 12 01 78 18 02")
      },
      test("protobuf.field-id numbers a field, and fields are written in number order") {
        roundTrip(Renumbered(1, 2, 3), "10 02 18 03 50 01") &&
        decodes("50 01 10 02 18 03", Renumbered(1, 2, 3))
      },
      test("another config key is ignored") {
        roundTrip(Annotated(1, 2), "10 02 20 01")
      },
      test("a derivation override of the term beats the annotation") {
        val byDeriver = Annotated.schema.derive(
          ProtobufCodecDeriver.withModifier(TypeId.of[Annotated], "a", Modifier.config("protobuf.field-id", "7"))
        )
        val byBuilder = Annotated.schema
          .deriving(ProtobufCodecDeriver)
          .modifier(TypeId.of[Annotated], "a", Modifier.config("protobuf.field-id", "8"))
          .derive
        roundTrip(Annotated(1, 2), "10 02 38 01", byDeriver) && roundTrip(Annotated(1, 2), "10 02 40 01", byBuilder)
      },
      test("protobuf.field-id on a type does not number a field") {
        roundTrip(UsesTagged(1, Tagged(2)), "08 01 12 02 08 02")
      },
      test("the descriptor carries the names, numbers and types of the fields") {
        val definition = recordCodec(codecOf[Renumbered]).messageDef
        val placed     = recordCodec(codecOf[Placed]).messageDef
        val pointRef   = placed.fields.head.tpe match {
          case ProtoType.MessageRef(point) => Some((point.baseName, point.fields.map(_.name)))
          case _                           => None
        }
        assertTrue(
          definition.baseName == "Renumbered",
          definition.kind == MessageKind.Record,
          definition.key == DefKey(TypeId.of[Renumbered], DefRole.Type),
          definition.fields == IndexedSeq(
            FieldDef("a", 10, FieldLabel.Singular, ProtoType.Scalar("int32")),
            FieldDef("b", 2, FieldLabel.Singular, ProtoType.Scalar("int32")),
            FieldDef("c", 3, FieldLabel.Singular, ProtoType.Scalar("int32"))
          ),
          placed.fields.map(field => (field.name, field.number, field.label)) ==
            IndexedSeq(("point", 1, FieldLabel.Singular), ("label", 2, FieldLabel.Singular)),
          pointRef == Some(("Point", IndexedSeq("x", "y"))),
          codecOf[NoDefaults].descriptor == ProtoType.MessageRef(recordCodec(codecOf[NoDefaults]).messageDef),
          recordCodec(codecOf[NoDefaults]).messageDef.fields.map(_.tpe).drop(1) ==
            IndexedSeq(ProtoType.Timestamp, ProtoType.Duration, ProtoType.Empty)
        )
      },
      test("the descriptor names follow the naming rules") {
        assertTrue(
          recordCodec(codecOf[Odd]).messageDef.fields.map(_.name) ==
            IndexedSeq("foo_bar", "a_b", "field_3", "_1st", "_t_", "my__field"),
          recordCodec(codecOf[Box[Int]]).messageDef.baseName == "BoxInt",
          recordCodec(codecOf[lower]).messageDef.baseName == "Lower",
          ProtobufCodec.int32Codec.rootMessage.messageDef.baseName == "IntValue",
          ProtobufCodec.int32Codec.rootMessage.messageDef.key == DefKey(TypeId.int, DefRole.Wrapper),
          ProtobufCodec.int32Codec.rootMessage.messageDef.fields ==
            IndexedSeq(FieldDef("value", 1, FieldLabel.Singular, ProtoType.Scalar("int32"))),
          ProtobufCodec.sint64Codec.descriptor == ProtoType.Scalar("sint64"),
          codecOf[Instant].rootMessage.messageDef.fields ==
            IndexedSeq(FieldDef("value", 1, FieldLabel.Singular, ProtoType.Timestamp)),
          ProtoModel.numberName(-2147483648) == "neg_2147483648",
          ProtoModel.fieldName("-", -1) == "field_neg_1",
          ProtoModel.memberName("java.lang.String", 1) == "string",
          ProtoModel.entryBaseName(TypeId.of[Box[Int]]) == "BoxIntEntry",
          ProtoModel.typeBaseName(TypeId.of[Map[String, Point]]) == "MapStringPoint"
        )
      }
    ),
    suite("presence")(
      test("zero scalars are left out and messages are always written") {
        roundTrip(Abc(0, "", 0L), "") &&
        roundTrip(Placed(Point(0, 0), ""), "0a 00") &&
        roundTrip(NoDefaults(Point(0, 0), Instant.EPOCH, Duration.ZERO, ()), "0a 00 12 00 1a 00 22 00")
      },
      test("fields may come in any order and a singular scalar takes the last value") {
        decodes("18 02 12 01 78 08 01", Abc(1, "x", 2L)) &&
        decodes("08 01 08 02 12 01 61 12 01 62", Abc(2, "b", 0L)) &&
        decodes("08 05 08 00", Abc(0, "", 0L))
      },
      test("a root wrapper writes its value with the presence of a record field") {
        roundTrip("", "", codecOf[String]) &&
        roundTrip("a", "0a 01 61", codecOf[String]) &&
        roundTrip((), "0a 00", codecOf[Unit]) &&
        roundTrip(
          UUID.fromString("00000000-0000-0000-0000-000000000000"),
          "0a 24 " + "30 " * 8 + "2d " + ("30 " * 4 + "2d ") * 3 + "30 " * 11 + "30",
          codecOf[UUID]
        )
      }
    ),
    suite("absent fields")(
      test("an absent zero-valued scalar is its zero value, whatever its Scala default") {
        decodes("", ZeroDefaults(0, "", 0.0, false, '\u0000', Year.of(0), ZoneOffset.UTC))
      },
      test("an absent message or zero-less scalar takes its Scala default") {
        decodes("", MessageDefaults())
      },
      test("a Scala default is the same instance on every decode") {
        val first  = codecOf[MessageDefaults].decode(Array.emptyByteArray)
        val second = codecOf[MessageDefaults].decode(Array.emptyByteArray)
        assertTrue(first.map(_.point) == Right(Point(3, 4)), first.toOption.get.point eq second.toOption.get.point)
      },
      test("an absent message without a default is decoded from zero bytes") {
        decodes("", NoDefaults(Point(0, 0), Instant.EPOCH, Duration.ZERO, ())) &&
        decodes("", Placed(Point(0, 0), "")) &&
        decodes("12 01 61", Placed(Point(0, 0), "a"))
      },
      test("an absent root wrapper value is the absent value of its type") {
        decodes("", 0, ProtobufCodec.sint32Codec) &&
        decodes("", "", codecOf[String]) &&
        decodes("", Instant.EPOCH, codecOf[Instant]) &&
        decodes("", Duration.ZERO, codecOf[Duration]) &&
        decodes("", (), codecOf[Unit]) &&
        decodes("", 0.0, codecOf[Double]) &&
        decodes("", Year.of(0), codecOf[Year])
      },
      test("an absent zero-less scalar without a default fails") {
        decodeError[Needs]("08 01", "Missing field number 2", ".") &&
        decodeError[UUID]("", "Missing field number 1", ".") &&
        decodeError[DayOfWeek]("", "Missing field number 1", ".") &&
        decodeError[LocalDate]("", "Missing field number 1", ".") &&
        decodeError[BigInt]("", "Missing field number 1", ".")
      },
      test("an error inside a zero-byte decode has the path of the absent field") {
        decodeError[HasNeeds]("", "Missing field number 2", ".needs") &&
        decodeError[HasNeeds]("0a 02 08 01", "Missing field number 2", ".needs")
      },
      test("a record that contains itself without an Option stops at the nesting limit") {
        val path = ".next" * 101
        decodeError[Loop]("", "Message nesting exceeds 100 levels", path) &&
        decodeError[Loop]("12 02 08 01", "Message nesting exceeds 100 levels", path)
      },
      test("the empty input decodes to the full default of 85 records, each absent field a value of its own") {
        val decoded = codecOf[A].decode(Array.emptyByteArray)
        val value   = decoded.toOption.get
        assertTrue(
          decoded == Right(a0),
          value.a ne value.b,
          value.c ne value.d,
          value.a.a ne value.a.b,
          value.a.a ne value.b.a,
          value.a.a.a ne value.a.a.b
        )
      },
      test("a Batch of 10,000 two-byte elements decodes to 850,000 records") {
        val bytes = new Array[Byte](20000)
        var idx   = 0
        while (idx < 10000) {
          bytes(idx * 2) = 0x0a
          idx += 1
        }
        decodesTo(codecOf[Batch].decode(bytes), Batch(List.fill(10000)(a0)))
      } @@ TestAspect.timeout(10.seconds),
      test("an absent optional, repeated, bytes or map field is None or empty, whatever its Scala default") {
        decodes("", Absents(None, Maybe.absent, Nil, Chunk.empty, Map.empty, None, Color.Red)) &&
        decodes("", NonSingularDefaults(None, Nil, Chunk.empty, Map.empty, Color.Red)) &&
        roundTrip(NonSingularDefaults(), "08 03 12 01 01 1a 01 01 22 05 0a 01 61 10 01 28 01")
      },
      test("a map entry without its value or key decodes the missing message from zero bytes") {
        decodes("0a 03 0a 01 61", Scores(Map("a" -> Nil))) &&
        decodes("0a 03 12 01 78", Keyed(Map(None -> "x"))) &&
        roundTrip(Keyed(Map(Some(1) -> "y", None -> "")), "0a 07 0a 02 08 01 12 01 79 0a 02 0a 00")
      },
      test("an absent variant or Either field fails with Missing field number N, unless it has a Scala default") {
        decodeError[Pay]("08 01 1a 02 08 00", "Missing field number 2", ".") &&
        decodeError[Pay]("12 02 12 00", "Missing field number 3", ".") &&
        decodes("12 02 12 00 1a 02 12 00", Pay(0, Payment.Cash, Right(""))) &&
        decodes("08 01", PayWithDefaults(1, Payment.Cash, Left(1)))
      },
      test("a newtype over an optional with an Int Scala type keeps the value in an Int register") {
        val codec = recordCodec(codecOf[Counted])
        roundTrip(Counted(5, -1), "08 05") &&
        roundTrip(Counted(0, 0), "08 00 10 00") &&
        roundTrip(Counted(-1, -1), "") &&
        decodes("08 05 10 07 10 08", Counted(5, 8)) &&
        decodeError[Counted]("08 80", "Unexpected end of input", ".n.wrapped.when[Some]") &&
        assertTrue(
          codec.table.slots.map(_.typeTag).toList == List(1, 1),
          codec.table.slots.forall(_.accIndex >= 0),
          codec.messageDef.fields == IndexedSeq(
            FieldDef("n", 1, FieldLabel.Optional, ProtoType.Scalar("int32")),
            FieldDef("m", 2, FieldLabel.Optional, ProtoType.Scalar("int32"))
          )
        )
      }
    ),
    suite("newtypes")(
      test("a newtype of every kind has the layout of the codec it wraps") {
        val value = Newtypes(
          Label(Point(1, 0)),
          Origin(Point(0, 0)),
          Tag(Payment.Cash),
          Stamp(Instant.EPOCH),
          MaybePoint(Some(Point(0, 2))),
          Ints(List(1)),
          Counts(Map("a" -> 1)),
          Hue(Color.Blue),
          List(Hue(Color.Red), Hue(Color.Blue))
        )
        val fields = recordCodec(codecOf[Newtypes]).messageDef.fields
        roundTrip(
          value,
          "0a 02 08 01 12 00 1a 02 12 00 22 00 2a 02 10 02 32 01 01 3a 05 0a 01 61 10 01 40 01 4a 02 00 01"
        ) &&
        assertTrue(
          fields.map(_.label) == IndexedSeq(
            FieldLabel.Singular,
            FieldLabel.Singular,
            FieldLabel.Singular,
            FieldLabel.Singular,
            FieldLabel.Optional,
            FieldLabel.Repeated,
            FieldLabel.Map(ProtoType.Scalar("string")),
            FieldLabel.Singular,
            FieldLabel.Repeated
          ),
          fields(3).tpe == ProtoType.Timestamp,
          fields(5).tpe == ProtoType.Scalar("int32"),
          codecOf[Ints].kind == CodecKind.Repeated,
          codecOf[Counts].kind == CodecKind.Map,
          codecOf[MaybePoint].kind == CodecKind.Optional,
          codecOf[Hue].kind == CodecKind.Enum,
          codecOf[Label].kind == CodecKind.Message
        )
      },
      test("an absent newtype follows the type it wraps") {
        decodes(
          "1a 02 12 00",
          Newtypes(
            Label(Point(0, 0)),
            Origin(Point(0, 0)),
            Tag(Payment.Cash),
            Stamp(Instant.EPOCH),
            MaybePoint(None),
            Ints(Nil),
            Counts(Map.empty),
            Hue(Color.Red),
            Nil
          )
        ) && decodeError[Newtypes]("", "Missing field number 3", ".")
      },
      test("a newtype over a record, a variant or Either is the root message, any other goes in a root wrapper") {
        roundTrip(Label(Point(1, 2)), "08 01 10 02") &&
        roundTrip(Tag(Payment.Cash), "12 00") &&
        roundTrip(Stamp(Instant.EPOCH), "0a 00") &&
        roundTrip(Ints(List(1, 2)), "0a 02 01 02") &&
        roundTrip(Hue(Color.Blue), "08 01") &&
        assertTrue(
          codecOf[Label].isRootMessage,
          codecOf[Tag].isRootMessage,
          !codecOf[Stamp].isRootMessage,
          codecOf[Label].rootMessage.messageDef.baseName == "Point",
          codecOf[Stamp].rootMessage.messageDef.baseName == "StampValue",
          codecOf[Ints].rootMessage.messageDef.baseName == "IntsValue"
        )
      },
      test("an error inside a newtype, or of its wrap, has .wrapped in its path") {
        decodeError[Newtypes]("0a 01 08 1a 02 12 00", "Unexpected end of input", ".label.wrapped.x") &&
        passedThroughError[Newtypes]("12 0b 08 ff ff ff ff ff ff ff ff ff 01 1a 02 12 00", ".origin.wrapped")(
          Origin.make(Point(-1, 0))
        ) &&
        decodeError[Newtypes]("1a 02 12 00 2a 01 08", "Unexpected end of input", ".maybe.wrapped.when[Some].x") &&
        decodeError[Newtypes]("1a 02 12 00 32 01 80", "Unexpected end of input", ".ints.wrapped.at(0)") &&
        decodeError[Newtypes](
          "1a 02 12 00 40 07",
          "Unknown value 7 of enum zio.blocks.schema.protobuf.ProtobufRecordSpec.Color",
          ".hue.wrapped"
        ) &&
        decodeError[Tag]("", "No case of zio.blocks.schema.protobuf.ProtobufRecordSpec.Payment is set", ".wrapped")
      },
      test("a newtype over a repeated field whose wrap rejects the decoded value fails at .wrapped") {
        passedThroughError[NonEmpty]("", ".wrapped")(NonEmpty.make(Nil)) &&
        passedThroughError[NonEmpty]("0a 00", ".wrapped")(NonEmpty.make(Nil)) &&
        roundTrip(NonEmpty.make(List(3)), "0a 01 03")
      },
      test("a newtype over an optional with an Int Scala type is wrapped as a repeated element") {
        roundTrip(CountedList(List(5, -1)), "0a 02 08 05 0a 00") &&
        assertTrue(
          recordCodec(codecOf[CountedList]).messageDef.fields.head.tpe match {
            case ProtoType.MessageRef(wrapper) =>
              wrapper.fields == IndexedSeq(FieldDef("value", 1, FieldLabel.Optional, ProtoType.Scalar("int32")))
            case _ => false
          }
        )
      }
    ),
    suite("integer encodings")(
      test("by type") {
        val codec = Delta.schema.derive(ProtobufCodecDeriver.withInstance[Long](ProtobufCodec.sint64Codec))
        val built = Pair.schema.deriving(ProtobufCodecDeriver).instance(TypeId.int, ProtobufCodec.fixed32Codec).derive
        roundTrip(Delta(-2L), "08 03", codec) && roundTrip(Pair(1, -1), "0d 01 00 00 00 15 ff ff ff ff", built)
      },
      test("by optic") {
        val codec = Pair.schema.deriving(ProtobufCodecDeriver).instance(Pair.left, ProtobufCodec.fixed32Codec).derive
        roundTrip(Pair(1, -1), "0d 01 00 00 00 10 ff ff ff ff ff ff ff ff ff 01", codec)
      },
      test("by parent type and field name") {
        val built = Pair.schema
          .deriving(ProtobufCodecDeriver)
          .instance(TypeId.of[Pair], "right", ProtobufCodec.sint32Codec)
          .derive
        val byDeriver =
          Pair.schema.derive(ProtobufCodecDeriver.withInstance(TypeId.of[Pair], "right", ProtobufCodec.uint32Codec))
        roundTrip(Pair(-1, -1), "08 ff ff ff ff ff ff ff ff ff 01 10 01", built) &&
        roundTrip(Pair(0, -1), "10 ff ff ff ff 0f", byDeriver)
      }
    ),
    suite("decode tables")(
      test("small field numbers use a direct table") {
        assertTrue(!recordCodec(codecOf[Abc]).table.isHashed) && roundTrip(Abc(1, "", 0L), "08 01") &&
        decodes("f8 ff ff ff 0f 01 a0 06 01 08 03", Abc(3, "", 0L))
      },
      test("a large field number uses a hash table") {
        val unknown = (1 to 200).filterNot(_ == 2).map(number => toHex(WireType.tagBytes(number, 0)) + " 07")
        assertTrue(recordCodec(codecOf[Sparse]).table.isHashed) &&
        roundTrip(Sparse(1, 2, 3, 4, 5), "10 02 c0 3e 01 b8 a3 09 05 80 e2 09 04 f8 ff ff ff 0f 03") &&
        decodes(unknown.mkString(" ") + " 10 09", Sparse(0, 9, 0, 0, 0))
      },
      test("a message with more than 64 fields tracks every field") {
        val value =
          Wide(f01 = 1, f65 = 65, f68 = 68, f69 = "s", f70 = UUID.fromString("00000000-0000-0000-0000-000000000070"))
        val codec   = codecOf[Wide]
        val encoded = codec.encode(value)
        assertTrue(recordCodec(codec).table.slots.length == 70, toHex(encoded.takeRight(39).take(3)) == "b2 04 24") &&
        roundTrip(value, codec) &&
        decodesEverywhere(encoded.take(encoded.length - 39) ++ encoded.takeRight(39), value, codec) &&
        decodeErrorBytes(encoded.take(encoded.length - 39), "Missing field number 70", ".", codec)
      }
    ),
    suite("merging")(
      test("occurrences of a message field are merged") {
        decodes("0a 02 08 01 10 05 0a 02 10 02", Outer(Inner(1, 2), 5)) &&
        decodes("0a 02 08 05 0a 02 08 00", Outer(Inner(0, 0), 0))
      },
      test("100 occurrences grow the range stack and decode once") {
        decodes(List.fill(100)("0a 02 08 07").mkString(" "), Outer(Inner(7, 0), 0))
      },
      test("100,000 occurrences decode, and the next decode starts with a small range stack") {
        val bytes = Array.fill(100000)(List[Byte](0x0a, 0x00)).flatten
        decodesTo(codecOf[Outer].decode(bytes), Outer(Inner(0, 0), 0)) &&
        decodes("0a 02 08 01", Outer(Inner(1, 0), 0))
      },
      test("a field split across two occurrences fails") {
        decodeError[Opt]("12 01 0a 12 02 01 61", "Unexpected end of input", ".value.typeUrl")
      },
      test("a long string resets the reader's character buffer on the next decode") {
        roundTrip("z" * 300000, codecOf[String]) && roundTrip("ok", "0a 02 6f 6b", codecOf[String])
      }
    ),
    suite("properties")(
      test("records holding every primitive round trip") {
        check(genAllPrimitives)(value => roundTrip(value))
      },
      test("primitive roots round trip") {
        for {
          ints    <- check(Gen.int)(value => roundTrip(value, ProtobufCodec.int32Codec))
          longs   <- check(Gen.long)(value => roundTrip(value, ProtobufCodec.sint64Codec))
          doubles <- check(genDouble)(value => roundTrip(value, codecOf[Double]))
          strings <- check(Gen.string)(value => roundTrip(value, codecOf[String]))
          chars   <- check(Gen.char)(value => roundTrip(value, codecOf[Char]))
        } yield ints && longs && doubles && strings && chars
      }
    )
  )
}
