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

import com.google.protobuf.{
  BoolValue,
  ByteString,
  BytesValue,
  DoubleValue,
  DynamicMessage,
  FloatValue,
  Int32Value,
  Int64Value,
  InvalidProtocolBufferException,
  Message,
  StringValue,
  UInt32Value,
  UnknownFieldSet,
  Duration => GoogleDuration,
  Empty => GoogleEmpty,
  Timestamp => GoogleTimestamp
}
import com.google.protobuf.DescriptorProtos.FieldDescriptorProto
import com.google.protobuf.Descriptors.{Descriptor, FieldDescriptor, FileDescriptor}
import com.google.protobuf.Descriptors.FieldDescriptor.JavaType
import zio.{Task, ZIO}
import zio.blocks.chunk.Chunk
import zio.blocks.maybe.Maybe
import zio.blocks.schema.{CompanionOptics, DynamicValue, Lens, Modifier, PrimitiveValue, Schema, SchemaBaseSpec}
import zio.blocks.schema.protobuf.GoldenVectors.GoldenVector
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.typeid.TypeId
import zio.test._
import java.time.{
  DayOfWeek,
  Duration,
  Instant,
  LocalDate,
  LocalDateTime,
  LocalTime,
  Month,
  MonthDay,
  OffsetDateTime,
  OffsetTime,
  Period,
  Year,
  YearMonth,
  ZoneId,
  ZoneOffset,
  ZonedDateTime
}
import java.util.{Currency, UUID}
import scala.jdk.CollectionConverters._

/**
 * Wire compatibility with Google's protobuf-java 4.37.0 (design 14.2 and the
 * interop matrix of 14.3). Every descriptor comes from protoc: `Protoc`
 * compiles the codec's `protoFile`, and none is built by hand (the unpacked
 * cases change only the `packed` option of a copy of protoc's descriptor).
 *
 * Each case pairs a Scala value with the message protobuf-java builds for it,
 * whose fields are given by number together with the name protoc must have
 * given them. Direction 1: protobuf-java parses the codec's bytes to exactly
 * that message, with no unknown field, and writes the same bytes back.
 * Direction 2: the codec decodes the bytes protobuf-java writes for that
 * message to the value.
 */
object ProtobufJavaInteropSpec extends SchemaBaseSpec {
  private[this] final val InteropPackage = "interop.v1"

  /**
   * A message: its fields, each by number, with the name protoc's descriptor
   * must have for it.
   */
  final case class Msg(fields: F*)

  /**
   * Field `number`, named `name` in protoc's descriptor, holding `value` (`Rep`
   * for a repeated field).
   */
  final case class F(number: Int, name: String, value: Any)

  /** The elements of a repeated field, a `map<>` field's entries included. */
  final case class Rep(elements: Any*)

  /** The enum value numbered `number`, named `name` in protoc's descriptor. */
  final case class En(name: String, number: Int)

  /** A `bytes` value, as hex. */
  final case class Bytes(hex: String)

  /**
   * A message that one of Google's generated classes built, such as
   * `com.google.protobuf.Timestamp`.
   */
  final case class Generated(message: Message)

  /**
   * An entry of a `map<>` field or of a declared entry message, with both
   * fields.
   */
  private[this] def entry(key: Any, value: Any): Msg = Msg(F(1, "key", key), F(2, "value", value))

  /**
   * A `DynamicValue` message whose `oneof` member `number`, named `name`, holds
   * `value`.
   */
  private[this] def dynamic(number: Int, name: String, value: Any): Msg = Msg(F(number, name, value))

  /** A `DynamicField` message. */
  private[this] def dynamicField(name: String, value: Msg): Msg = Msg(F(1, "name", name), F(2, "value", value))

  case class Point(x: Int, y: Int)
  object Point {
    implicit val schema: Schema[Point] = Schema.derived
  }

  enum Tier derives Schema {
    case Free, Pro
  }

  case class Line(start: Point, end: Point, label: String)
  object Line {
    implicit val schema: Schema[Line] = Schema.derived
  }

  case class Primitives(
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
  object Primitives {
    implicit val schema: Schema[Primitives] = Schema.derived
  }

  /** The example of design 8.1. */
  object Shop {
    case class Address(street: String, city: String)

    sealed trait Contact
    object Contact {
      case class Email(address: String) extends Contact
      case class Phone(number: String)  extends Contact
      case object NoContact             extends Contact

      implicit val schema: Schema[Contact] = Schema.derived
    }

    case class Customer(
      id: Long,
      name: String,
      address: Option[Address],
      tags: List[String],
      scores: Map[String, Int],
      contact: Contact,
      tier: Tier,
      @Modifier.config("protobuf.field-id", "10") since: Instant
    )
    object Customer {
      implicit val schema: Schema[Customer] = Schema.derived
    }
  }

  case class Optionals(
    int: Option[Int],
    string: Option[String],
    point: Option[Point],
    tier: Option[Tier],
    double: Maybe[Double],
    flag: Maybe[Boolean]
  )
  object Optionals {
    implicit val schema: Schema[Optionals] = Schema.derived
  }

  case class Repeated(
    bools: List[Boolean],
    ints: Vector[Int],
    longs: Chunk[Long],
    chars: List[Char],
    shorts: List[Short],
    floats: Array[Float],
    doubles: List[Double],
    tiers: List[Tier],
    strings: List[String],
    blobs: List[Chunk[Byte]],
    points: List[Point]
  )
  object Repeated {
    implicit val schema: Schema[Repeated] = Schema.derived
  }

  /**
   * `map<>` fields with the key families of 4.6: int32, int64, bool, string and
   * uint32, also by mapping.
   */
  case class Keyed(
    byInt: Map[Int, String],
    byLong: Map[Long, Int],
    byBool: Map[Boolean, Double],
    byString: Map[String, Point],
    byChar: Map[Char, Long],
    byUuid: Map[UUID, Boolean],
    byDay: Map[DayOfWeek, String],
    byShort: Map[Short, Tier]
  )
  object Keyed {
    implicit val schema: Schema[Keyed] = Schema.derived
  }

  case class Scores(m: Map[String, List[Int]])
  object Scores {
    implicit val schema: Schema[Scores] = Schema.derived
  }

  /**
   * The map rule of design 8.2: the field becomes `cache_2`, so its entry type
   * does not hide `CacheEntry`.
   */
  object Caching {
    case class CacheEntry(hits: Int)

    case class Cache(cache: Map[String, CacheEntry])
    object Cache {
      implicit val schema: Schema[Cache] = Schema.derived
    }
  }

  /**
   * Declared `<Map>Entry` messages: keys of a float, record, enum and
   * well-known type (4.6).
   */
  case class Declared(
    byDouble: Map[Double, String],
    byPoint: Map[Point, Int],
    byTier: Map[Tier, Point],
    byInstant: Map[Instant, String]
  )
  object Declared {
    implicit val schema: Schema[Declared] = Schema.derived
  }

  sealed trait Payment
  object Payment {
    case class Card(number: String) extends Payment
    @Modifier.config("protobuf.field-id", "7")
    case class Cash(cents: Long) extends Payment
    case object Free             extends Payment

    implicit val schema: Schema[Payment] = Schema.derived
  }

  sealed trait Shape
  object Shape {
    case class Circle(radius: Double) extends Shape
    sealed trait Named                extends Shape
    case object A                     extends Named
    case object B                     extends Named

    implicit val schema: Schema[Shape] = Schema.derived
  }

  /**
   * A Scala 3 enum whose singleton case carries an override on its own schema
   * (5.1).
   */
  enum Level derives Schema {
    case Low
    @Modifier.config("protobuf.field-id", "5")
    case High
    case Mid
  }

  sealed trait Pet
  object Pet {
    case object Cat extends Pet
    @Modifier.config("protobuf.field-id", "9")
    case object Dog extends Pet

    implicit val schema: Schema[Pet] = Schema.derived
  }

  /** A nested enumeration, flattened into one enum (4.7). */
  sealed trait Tone
  object Tone {
    sealed trait Warm  extends Tone
    case object Red    extends Warm
    case object Orange extends Warm
    case object Blue   extends Tone

    implicit val schema: Schema[Tone] = Schema.derived
  }

  /** The negative enum numbers of review NIT 2. */
  enum Op derives Schema {
    case Minus
    @Modifier.config("protobuf.field-id", "-1")
    case `+`
    @Modifier.config("protobuf.field-id", "-2147483648")
    case `-`
  }

  case class Enums(level: Level, pet: Pet, tone: Tone, op: Op)
  object Enums {
    implicit val schema: Schema[Enums] = Schema.derived
  }

  case class Ops(ops: List[Op])
  object Ops {
    implicit val schema: Schema[Ops] = Schema.derived
  }

  /** Every shape of design 4.8. */
  case class Nested(
    optOpt: Option[Option[Int]],
    optList: Option[List[Int]],
    listOpt: List[Option[Int]],
    listList: List[List[Int]],
    listMap: List[Map[String, Int]],
    mapList: Map[String, List[Int]],
    mapDouble: Map[Double, String],
    eitherOpt: Either[Option[Int], String]
  )
  object Nested {
    implicit val schema: Schema[Nested] = Schema.derived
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

  case class Node(next: Option[Node])
  object Node {
    implicit val schema: Schema[Node] = Schema.derived
  }

  case class Blank()
  object Blank {
    implicit val schema: Schema[Blank] = Schema.derived
  }

  case class Event(at: Instant, took: Duration, done: Unit)
  object Event {
    implicit val schema: Schema[Event] = Schema.derived
  }

  case class Dynamics(
    one: DynamicValue,
    maybe: Option[DynamicValue],
    many: List[DynamicValue],
    byName: Map[String, DynamicValue],
    byValue: Map[DynamicValue, Int]
  )
  object Dynamics {
    implicit val schema: Schema[Dynamics] = Schema.derived
  }

  case class Age(years: Int)
  object Age {
    implicit val typeId: TypeId[Age] = TypeId.of[Age]
    implicit val schema: Schema[Age] = Schema[Int].transform[Age](Age(_), _.years)
  }

  case class Sparse(
    @Modifier.config("protobuf.field-id", "536870911") last: Long,
    @Modifier.config("protobuf.field-id", "1") first: String,
    @Modifier.config("protobuf.field-id", "18999") below: Int,
    @Modifier.config("protobuf.field-id", "20000") above: Boolean,
    middle: Int
  )
  object Sparse {
    implicit val schema: Schema[Sparse] = Schema.derived
  }

  case class Ints(single: Int, many: List[Int], byKey: Map[Int, String], byValue: Map[String, Int])
  object Ints {
    implicit val schema: Schema[Ints] = Schema.derived
  }

  case class Longs(single: Long, many: List[Long], byKey: Map[Long, String], byValue: Map[String, Long])
  object Longs {
    implicit val schema: Schema[Longs] = Schema.derived
  }

  /**
   * The example of design 8.3: `customer.billing.zip` is `sint32`,
   * `referrer.billing.zip` stays `int32`.
   */
  object Dedup {
    case class Address(zip: Int)

    case class Customer(billing: Address)

    case class Order(customer: Customer, referrer: Customer)
    object Order extends CompanionOptics[Order] {
      implicit val schema: Schema[Order] = Schema.derived
      val customerZip: Lens[Order, Int]  = $(_.customer.billing.zip)
    }

    val codec: ProtobufCodec[Order] =
      Order.schema.deriving(ProtobufCodecDeriver).instance(Order.customerZip, ProtobufCodec.sint32Codec).derive
  }

  case class Shipment(google: String, at: Instant, took: Duration)
  object Shipment {
    implicit val schema: Schema[Shipment] = Schema.derived
  }

  /**
   * Builds `message` on `descriptor`, checking each field's number, name and
   * label against protoc's descriptor.
   */
  private[this] def build(descriptor: Descriptor, message: Msg): DynamicMessage = {
    val builder = DynamicMessage.newBuilder(descriptor)
    message.fields.foreach { case F(number, name, value) =>
      val field = descriptor.findFieldByNumber(number)
      if (field eq null) mismatch(s"${descriptor.getFullName} has no field number $number")
      if (field.getName != name) {
        mismatch(s"Field $number of ${descriptor.getFullName} is named ${field.getName}, not $name")
      }
      value match {
        case Rep(elements*) =>
          if (!field.isRepeated) mismatch(s"${field.getFullName} is not repeated")
          elements.foreach(element => builder.addRepeatedField(field, javaValue(field, element)))
        case _ =>
          if (field.isRepeated) mismatch(s"${field.getFullName} is repeated: give its elements with Rep")
          builder.setField(field, javaValue(field, value))
      }
    }
    builder.build()
  }

  /** `value` as protobuf-java's reflection API holds a value of `field`. */
  private[this] def javaValue(field: FieldDescriptor, value: Any): AnyRef = (field.getJavaType, value) match {
    case (JavaType.INT, x: Int)             => Int.box(x)
    case (JavaType.LONG, x: Long)           => Long.box(x)
    case (JavaType.FLOAT, x: Float)         => Float.box(x)
    case (JavaType.DOUBLE, x: Double)       => Double.box(x)
    case (JavaType.BOOLEAN, x: Boolean)     => Boolean.box(x)
    case (JavaType.STRING, x: String)       => x
    case (JavaType.BYTE_STRING, Bytes(hex)) => ByteString.copyFrom(fromHex(hex))
    case (JavaType.ENUM, En(name, number))  =>
      val enumValue = field.getEnumType.findValueByNumber(number)
      if ((enumValue eq null) || enumValue.getName != name) {
        mismatch(s"Value $number of ${field.getEnumType.getFullName} is ${Option(enumValue).map(_.getName)}, not $name")
      }
      enumValue
    case (JavaType.MESSAGE, nested: Msg)    => build(field.getMessageType, nested)
    case (JavaType.MESSAGE, Generated(gen)) =>
      val expected = field.getMessageType.getFullName
      if (gen.getDescriptorForType.getFullName != expected) {
        mismatch(s"${field.getFullName} is a $expected, not a ${gen.getDescriptorForType.getFullName}")
      }
      DynamicMessage.parseFrom(field.getMessageType, gen.toByteString)
    case _ => mismatch(s"${field.getFullName} (${field.getType}) cannot hold $value")
  }

  /** Fails the test: the expected message does not fit protoc's descriptor. */
  private[this] def mismatch(message: String): Nothing = throw new AssertionError(message)

  /**
   * Whether `message` or a message inside it kept fields that its descriptor
   * does not know.
   */
  private[this] def hasUnknownFields(message: Message): Boolean =
    !message.getUnknownFields.asMap.isEmpty || message.getAllFields.asScala.exists { case (field, value) =>
      field.getJavaType == JavaType.MESSAGE && (value match {
        case elements: java.util.List[?] =>
          elements.asScala.exists(element => hasUnknownFields(element.asInstanceOf[Message]))
        case nested => hasUnknownFields(nested.asInstanceOf[Message])
      })
    }

  /**
   * protoc's descriptor of the root message of `codec`'s file in `packageName`.
   */
  private[this] def rootOf(codec: ProtobufCodec[?], packageName: String = InteropPackage): Descriptor =
    Protoc.rootMessage(codec.protoFile(packageName))

  /**
   * Direction 1: protobuf-java parses `codec.encode(value)` to `message`, with
   * no unknown field, and writes the same bytes (which are `hex`, when given).
   */
  private[this] def toJava[A](
    codec: ProtobufCodec[A],
    value: A,
    message: Msg,
    hex: Option[String],
    packageName: String
  ): Task[TestResult] =
    ZIO.attemptBlocking {
      val root   = rootOf(codec, packageName)
      val bytes  = codec.encode(value)
      val parsed = DynamicMessage.parseFrom(root, bytes)
      assertTrue(
        parsed == build(root, message),
        !hasUnknownFields(parsed),
        toHex(parsed.toByteArray) == toHex(bytes)
      ) &&
      hex.fold(assertCompletes)(expected => assertTrue(toHex(bytes) == normalize(expected)))
    }

  /**
   * Direction 2: the codec decodes the bytes protobuf-java writes for `message`
   * (`hex`, when given) to `expected`.
   */
  private[this] def fromJava[A](
    codec: ProtobufCodec[A],
    message: Msg,
    expected: A,
    hex: Option[String],
    packageName: String
  ): Task[TestResult] =
    ZIO.attemptBlocking {
      val bytes = build(rootOf(codec, packageName), message).toByteArray
      decodesTo(codec.decode(bytes), expected) &&
      hex.fold(assertCompletes)(written => assertTrue(toHex(bytes) == normalize(written)))
    }

  /**
   * `value` and `message` in both directions, on protoc's descriptor of
   * `codec`'s file in `packageName`.
   */
  private[this] def bothWith[A](
    name: String,
    codec: ProtobufCodec[A],
    value: A,
    message: Msg,
    hex: Option[String] = None,
    packageName: String = InteropPackage
  ): Spec[Any, Throwable] =
    suite(name)(
      test("protobuf-java parses the codec's bytes")(toJava(codec, value, message, hex, packageName)),
      test("the codec decodes protobuf-java's bytes")(fromJava(codec, message, value, hex, packageName))
    )

  private[this] def both[A](name: String, value: A, message: Msg, hex: Option[String] = None)(implicit
    schema: Schema[A]
  ): Spec[Any, Throwable] = bothWith(name, codecOf[A], value, message, hex)

  /**
   * Direction 2 alone, for messages whose bytes the codec does not write itself
   * (unset or explicit fields).
   */
  private[this] def fromJavaOnly[A](
    name: String,
    codec: ProtobufCodec[A],
    message: Msg,
    expected: A,
    hex: Option[String] = None
  ): Spec[Any, Throwable] = test(name)(fromJava(codec, message, expected, hex, InteropPackage))

  /**
   * The concatenation of the bytes protobuf-java writes for `messages`, which
   * protobuf-java parses as `mergeFrom` merges the messages, decodes to
   * `expected`, and `expected` encodes to protobuf-java's merged message.
   */
  private[this] def merged[A](
    name: String,
    codec: ProtobufCodec[A],
    messages: List[Msg],
    expected: A
  ): Spec[Any, Throwable] =
    test(name) {
      ZIO.attemptBlocking {
        val root       = rootOf(codec)
        val parts      = messages.map(build(root, _))
        val bytes      = parts.map(_.toByteArray).reduce(_ ++ _)
        val javaMerged = parts.reduce((earlier, later) => earlier.toBuilder.mergeFrom(later).build())
        assertTrue(DynamicMessage.parseFrom(root, bytes) == javaMerged) &&
        decodesTo(codec.decode(bytes), expected) &&
        assertTrue(DynamicMessage.parseFrom(root, codec.encode(expected)) == javaMerged)
      }
    }

  /**
   * protoc's descriptor of `root` with `[packed = false]` on every repeated
   * scalar and enum field of its file.
   */
  private[this] def unpackedCopy(root: Descriptor): Descriptor = {
    val file  = root.getFile
    val proto = file.toProto.toBuilder
    proto.getMessageTypeBuilderList.asScala.foreach { message =>
      message.getFieldBuilderList.asScala.foreach { field =>
        val packable = field.getType match {
          case FieldDescriptorProto.Type.TYPE_STRING | FieldDescriptorProto.Type.TYPE_BYTES |
              FieldDescriptorProto.Type.TYPE_MESSAGE | FieldDescriptorProto.Type.TYPE_GROUP =>
            false
          case _ => true
        }
        if (packable && field.getLabel == FieldDescriptorProto.Label.LABEL_REPEATED) {
          field.getOptionsBuilder.setPacked(false)
        }
      }
    }
    FileDescriptor.buildFrom(proto.build(), file.getDependencies.asScala.toArray).findMessageTypeByName(root.getName)
  }

  /**
   * protobuf-java writes `message` unpacked, as `hex`, and the codec decodes it
   * to `expected`.
   */
  private[this] def unpacked[A](
    name: String,
    codec: ProtobufCodec[A],
    message: Msg,
    expected: A,
    hex: String
  ): Spec[Any, Throwable] =
    test(name) {
      ZIO.attemptBlocking {
        val bytes = build(unpackedCopy(rootOf(codec)), message).toByteArray
        assertTrue(toHex(bytes) == normalize(hex)) && decodesTo(codec.decode(bytes), expected)
      }
    }

  /**
   * For each value, the codec writes the bytes of Google's wrapper message `M`,
   * which its generated class parses and writes back, and the codec decodes
   * what the generated class writes (4.1).
   */
  private[this] def googleWrapper[A, M <: Message](name: String, codec: ProtobufCodec[A], values: List[A])(
    toGoogle: A => M,
    parse: Array[Byte] => M
  ): Spec[Any, Throwable] =
    test(name) {
      ZIO.attemptBlocking {
        values.map { value =>
          val bytes  = codec.encode(value)
          val google = toGoogle(value)
          assertTrue(parse(bytes) == google, toHex(google.toByteArray) == toHex(bytes)) &&
          decodesTo(codec.decode(google.toByteArray), value)
        }.reduce(_ && _)
      }
    }

  /**
   * protobuf-java parses the vector's bytes without unknown fields on protoc's
   * descriptor and writes them back.
   */
  private[this] def replay[A](vector: GoldenVector[A]): Spec[Any, Throwable] =
    test(vector.name) {
      ZIO.attemptBlocking {
        val parsed = DynamicMessage.parseFrom(rootOf(vector.codec), fromHex(vector.hex))
        assertTrue(!hasUnknownFields(parsed), toHex(parsed.toByteArray) == normalize(vector.hex))
      }
    }

  /**
   * The message of the `InvalidProtocolBufferException` that `call` throws, or
   * `None` when it returns.
   */
  private[this] def javaError(call: => Any): Option[String] =
    try {
      call
      None
    } catch {
      case error: InvalidProtocolBufferException => Some(error.getMessage)
    }

  private[this] val tooDeep =
    "Protocol message had too many levels of nesting.  May be malicious.  " +
      "Use setRecursionLimit() to increase the recursion depth limit."

  /** A `Node` with `depth` nested `Some`s. */
  private[this] def nodes(depth: Int): Node = (1 to depth).foldLeft(Node(None))((inner, _) => Node(Some(inner)))

  /** `depth` nested groups of field 1, which no field of `Blank` knows. */
  private[this] def groups(depth: Int): Array[Byte] = fromHex(("0b " * depth) + ("0c " * depth))

  private[this] val primitives = Primitives(
    unit = (),
    boolean = true,
    byte = -1,
    short = 300,
    int = -150,
    long = Long.MinValue,
    float = 1.5f,
    double = -2.5,
    char = '\u00e9',
    string = "h\u00e9llo \ud83d\ude00",
    bigInt = BigInt("-12345678901234567890"),
    bigDecimal = BigDecimal("1.50"),
    dayOfWeek = DayOfWeek.SUNDAY,
    duration = Duration.ofSeconds(-1L, 500000000L),
    instant = Instant.ofEpochSecond(1700000000L, 5L),
    localDate = LocalDate.of(2024, 2, 29),
    localDateTime = LocalDateTime.of(2024, 2, 29, 10, 15, 30),
    localTime = LocalTime.of(10, 15, 30),
    month = Month.DECEMBER,
    monthDay = MonthDay.of(12, 3),
    offsetDateTime = OffsetDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneOffset.ofHours(1)),
    offsetTime = OffsetTime.of(10, 15, 30, 0, ZoneOffset.ofHours(-5)),
    period = Period.of(1, 2, 3),
    year = Year.of(2024),
    yearMonth = YearMonth.of(2024, 2),
    zoneId = ZoneId.of("Europe/Paris"),
    zoneOffset = ZoneOffset.ofHours(1),
    zonedDateTime = ZonedDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneId.of("Europe/Paris")),
    currency = Currency.getInstance("EUR"),
    uuid = UUID.fromString("123e4567-e89b-12d3-a456-426614174000")
  )

  /** `primitives` with every field that has a proto3 zero value at it. */
  private[this] val zeros = primitives.copy(
    unit = (),
    boolean = false,
    byte = 0,
    short = 0,
    int = 0,
    long = 0L,
    float = 0.0f,
    double = 0.0,
    char = '\u0000',
    string = "",
    duration = Duration.ZERO,
    instant = Instant.EPOCH,
    year = Year.of(0),
    zoneOffset = ZoneOffset.UTC
  )

  /** The fields of `primitives` that have a zero value or are messages. */
  private[this] val withZero: List[F] = List(
    F(1, "unit", Msg()),
    F(2, "boolean", true),
    F(3, "byte", -1),
    F(4, "short", 300),
    F(5, "int", -150),
    F(6, "long", Long.MinValue),
    F(7, "float", 1.5f),
    F(8, "double", -2.5),
    F(9, "char", 0xe9),
    F(10, "string", "h\u00e9llo \ud83d\ude00"),
    F(14, "duration", Msg(F(2, "nanos", -500000000))),
    F(15, "instant", Msg(F(1, "seconds", 1700000000L), F(2, "nanos", 5))),
    F(24, "year", 2024),
    F(27, "zone_offset", 3600)
  )

  /**
   * The same fields of `zeros`, set explicitly: protobuf-java writes only the
   * messages.
   */
  private[this] val atZero: List[F] = List(
    F(1, "unit", Msg()),
    F(2, "boolean", false),
    F(3, "byte", 0),
    F(4, "short", 0),
    F(5, "int", 0),
    F(6, "long", 0L),
    F(7, "float", 0.0f),
    F(8, "double", 0.0),
    F(9, "char", 0),
    F(10, "string", ""),
    F(14, "duration", Msg()),
    F(15, "instant", Msg()),
    F(24, "year", 0),
    F(27, "zone_offset", 0)
  )

  /**
   * The fields of `primitives` and `zeros` that have no zero value, so every
   * message holds them.
   */
  private[this] val withoutZero: List[F] = List(
    F(11, "big_int", "-12345678901234567890"),
    F(12, "big_decimal", "1.50"),
    F(13, "day_of_week", 7),
    F(16, "local_date", "2024-02-29"),
    F(17, "local_date_time", "2024-02-29T10:15:30"),
    F(18, "local_time", "10:15:30"),
    F(19, "month", 12),
    F(20, "month_day", "--12-03"),
    F(21, "offset_date_time", "2024-02-29T10:15:30+01:00"),
    F(22, "offset_time", "10:15:30-05:00"),
    F(23, "period", "P1Y2M3D"),
    F(25, "year_month", "2024-02"),
    F(26, "zone_id", "Europe/Paris"),
    F(28, "zoned_date_time", "2024-02-29T10:15:30+01:00[Europe/Paris]"),
    F(29, "currency", "EUR"),
    F(30, "uuid", "123e4567-e89b-12d3-a456-426614174000")
  )

  private[this] val customer = Shop.Customer(
    id = 42L,
    name = "Ada",
    address = Some(Shop.Address("1 Main St", "Springfield")),
    tags = List("vip", "beta"),
    scores = Map("math" -> 90, "art" -> 0),
    contact = Shop.Contact.Email("ada@example.com"),
    tier = Tier.Pro,
    since = Instant.ofEpochSecond(1700000000L, 123000000L)
  )

  private[this] val customerMessage = Msg(
    F(1, "id", 42L),
    F(2, "name", "Ada"),
    F(3, "address", Msg(F(1, "street", "1 Main St"), F(2, "city", "Springfield"))),
    F(4, "tags", Rep("vip", "beta")),
    F(5, "scores", Rep(entry("math", 90), entry("art", 0))),
    F(6, "contact", Msg(F(1, "email", Msg(F(1, "address", "ada@example.com"))))),
    F(7, "tier", En("TIER_PRO", 1)),
    F(10, "since", Msg(F(1, "seconds", 1700000000L), F(2, "nanos", 123000000)))
  )

  private[this] def int(value: Int): DynamicValue = DynamicValue.Primitive(PrimitiveValue.Int(value))

  private[this] def string(value: String): DynamicValue = DynamicValue.Primitive(PrimitiveValue.String(value))

  private[this] val dynamicRecord: DynamicValue = DynamicValue.Record(
    "name" -> string("x"),
    "n"    -> int(0),
    "tags" -> DynamicValue.Sequence(string("a"), DynamicValue.Null),
    "m"    -> DynamicValue.Map(int(1) -> DynamicValue.Primitive(PrimitiveValue.Boolean(true))),
    "v"    -> DynamicValue.Variant("c", DynamicValue.Primitive(PrimitiveValue.Instant(Instant.ofEpochSecond(5L)))),
    "u"    -> DynamicValue.unit
  )

  private[this] val dynamicRecordMessage = dynamic(
    31,
    "record_value",
    Msg(
      F(
        1,
        "fields",
        Rep(
          dynamicField("name", dynamic(10, "string_value", "x")),
          dynamicField("n", dynamic(5, "int_value", 0)),
          dynamicField(
            "tags",
            dynamic(
              33,
              "sequence_value",
              Msg(F(1, "elements", Rep(dynamic(10, "string_value", "a"), dynamic(35, "null_value", Msg()))))
            )
          ),
          dynamicField(
            "m",
            dynamic(
              34,
              "map_value",
              Msg(F(1, "entries", Rep(entry(dynamic(5, "int_value", 1), dynamic(2, "boolean_value", true)))))
            )
          ),
          dynamicField(
            "v",
            dynamic(
              32,
              "variant_value",
              Msg(F(1, "case_name", "c"), F(2, "value", dynamic(15, "instant_value", Msg(F(1, "seconds", 5L)))))
            )
          ),
          dynamicField("u", dynamic(1, "unit_value", Msg()))
        )
      )
    )
  )

  /**
   * The primitives that `dynamicRecord` does not hold, each with its `oneof`
   * member.
   */
  private[this] val dynamicPrimitives: List[(PrimitiveValue, Msg)] = List(
    PrimitiveValue.Boolean(false)                                -> dynamic(2, "boolean_value", false),
    PrimitiveValue.Byte(-1)                                      -> dynamic(3, "byte_value", -1),
    PrimitiveValue.Short(300)                                    -> dynamic(4, "short_value", 300),
    PrimitiveValue.Long(Long.MaxValue)                           -> dynamic(6, "long_value", Long.MaxValue),
    PrimitiveValue.Float(-1.5f)                                  -> dynamic(7, "float_value", -1.5f),
    PrimitiveValue.Double(0.0)                                   -> dynamic(8, "double_value", 0.0),
    PrimitiveValue.Char('\ud800')                                -> dynamic(9, "char_value", 0xd800),
    PrimitiveValue.BigInt(BigInt(-42))                           -> dynamic(11, "big_int_value", "-42"),
    PrimitiveValue.BigDecimal(BigDecimal("-1.50"))               -> dynamic(12, "big_decimal_value", "-1.50"),
    PrimitiveValue.DayOfWeek(DayOfWeek.MONDAY)                   -> dynamic(13, "day_of_week_value", 1),
    PrimitiveValue.Duration(Duration.ofSeconds(-1L, 500000000L)) ->
      dynamic(14, "duration_value", Msg(F(2, "nanos", -500000000))),
    PrimitiveValue.LocalDate(LocalDate.of(2024, 2, 29))                     -> dynamic(16, "local_date_value", "2024-02-29"),
    PrimitiveValue.LocalDateTime(LocalDateTime.of(2024, 2, 29, 10, 15, 30)) ->
      dynamic(17, "local_date_time_value", "2024-02-29T10:15:30"),
    PrimitiveValue.LocalTime(LocalTime.of(10, 15, 30))                                                  -> dynamic(18, "local_time_value", "10:15:30"),
    PrimitiveValue.Month(Month.DECEMBER)                                                                -> dynamic(19, "month_value", 12),
    PrimitiveValue.MonthDay(MonthDay.of(12, 3))                                                         -> dynamic(20, "month_day_value", "--12-03"),
    PrimitiveValue.OffsetDateTime(OffsetDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneOffset.ofHours(1))) ->
      dynamic(21, "offset_date_time_value", "2024-02-29T10:15:30+01:00"),
    PrimitiveValue.OffsetTime(OffsetTime.of(10, 15, 30, 0, ZoneOffset.ofHours(-5))) ->
      dynamic(22, "offset_time_value", "10:15:30-05:00"),
    PrimitiveValue.Period(Period.of(1, 2, 3))                                                             -> dynamic(23, "period_value", "P1Y2M3D"),
    PrimitiveValue.Year(Year.of(0))                                                                       -> dynamic(24, "year_value", 0),
    PrimitiveValue.YearMonth(YearMonth.of(2024, 2))                                                       -> dynamic(25, "year_month_value", "2024-02"),
    PrimitiveValue.ZoneId(ZoneId.of("Europe/Paris"))                                                      -> dynamic(26, "zone_id_value", "Europe/Paris"),
    PrimitiveValue.ZoneOffset(ZoneOffset.UTC)                                                             -> dynamic(27, "zone_offset_value", 0),
    PrimitiveValue.ZonedDateTime(ZonedDateTime.of(2024, 2, 29, 10, 15, 30, 0, ZoneId.of("Europe/Paris"))) ->
      dynamic(28, "zoned_date_time_value", "2024-02-29T10:15:30+01:00[Europe/Paris]"),
    PrimitiveValue.Currency(Currency.getInstance("EUR"))                         -> dynamic(29, "currency_value", "EUR"),
    PrimitiveValue.UUID(UUID.fromString("123e4567-e89b-12d3-a456-426614174000")) ->
      dynamic(30, "uuid_value", "123e4567-e89b-12d3-a456-426614174000")
  )

  private[this] val dynamicSequence: DynamicValue =
    DynamicValue.Sequence(dynamicPrimitives.map((value, _) => DynamicValue.Primitive(value): DynamicValue)*)

  private[this] val valueNames = List("zero", "one", "minus one", "min", "max")

  /**
   * An integer encoding in the four positions of `codec`'s record: the singular
   * field 1, the packed repeated field 2, the key of the `map<>` field 3 and
   * the value of the `map<>` field 4, each holding 0, 1, -1, min and max
   * (`values`), plus the repeated field as protobuf-java writes it unpacked.
   */
  private[this] def encoding[A, R](
    name: String,
    codec: ProtobufCodec[R],
    tpe: FieldDescriptor.Type,
    values: List[A],
    record: (A, List[A], Map[A, String], Map[String, A]) => R,
    unpackedHex: String
  ): Spec[Any, Throwable] = {
    val byKey      = values.zip(valueNames)
    val byValue    = valueNames.zip(values)
    val descriptor = test("protoc's descriptor has the encoding in all four positions") {
      ZIO.attemptBlocking {
        val root    = rootOf(codec)
        val keys    = root.findFieldByNumber(3)
        val entries = root.findFieldByNumber(4)
        assertTrue(
          root.findFieldByNumber(1).getType == tpe,
          root.findFieldByNumber(2).getType == tpe,
          root.findFieldByNumber(2).isPacked,
          keys.isMapField,
          keys.getMessageType.findFieldByNumber(1).getType == tpe,
          entries.isMapField,
          entries.getMessageType.findFieldByNumber(2).getType == tpe
        )
      }
    }
    val unpackedElements = unpacked(
      "protobuf-java's unpacked elements decode",
      codec,
      Msg(F(2, "many", Rep(values(1), values(2)))),
      record(values(0), List(values(1), values(2)), Map.empty, Map.empty),
      unpackedHex
    )
    val singles = values.map { single =>
      bothWith(
        s"the singular field at $single",
        codec,
        record(single, values, byKey.toMap, byValue.toMap),
        Msg(
          F(1, "single", single),
          F(2, "many", Rep(values*)),
          F(3, "by_key", Rep(byKey.map((key, text) => entry(key, text))*)),
          F(4, "by_value", Rep(byValue.map((text, value) => entry(text, value))*))
        )
      )
    }
    suite(name)((descriptor :: unpackedElements :: singles)*)
  }

  private[this] def intEncoding(
    name: String,
    codec: ProtobufCodec[Int],
    tpe: FieldDescriptor.Type,
    unpackedHex: String
  ): Spec[Any, Throwable] =
    encoding(
      name,
      Ints.schema.derive(ProtobufCodecDeriver.withInstance[Int](codec)),
      tpe,
      List(0, 1, -1, Int.MinValue, Int.MaxValue),
      Ints.apply,
      unpackedHex
    )

  private[this] def longEncoding(
    name: String,
    codec: ProtobufCodec[Long],
    tpe: FieldDescriptor.Type,
    unpackedHex: String
  ): Spec[Any, Throwable] =
    encoding(
      name,
      Longs.schema.derive(ProtobufCodecDeriver.withInstance[Long](codec)),
      tpe,
      List(0L, 1L, -1L, Long.MinValue, Long.MaxValue),
      Longs.apply,
      unpackedHex
    )

  private[this] val unionCodec: ProtobufCodec[Int | String] = codecOf(using GoldenVectors.unionSchema)

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufJavaInteropSpec")(
    suite("records with every primitive and nested records")(
      both("every primitive", primitives, Msg((withZero ++ withoutZero)*)),
      both("every primitive, the zero values set explicitly", zeros, Msg((atZero ++ withoutZero)*)),
      fromJavaOnly("unset fields take their zero values", codecOf[Primitives], Msg(withoutZero*), zeros),
      both(
        "nested records",
        Line(Point(1, 2), Point(0, 0), "a"),
        Msg(F(1, "start", Msg(F(1, "x", 1), F(2, "y", 2))), F(2, "end", Msg()), F(3, "label", "a")),
        Some("0a 04 08 01 10 02 12 00 1a 01 61")
      ),
      fromJavaOnly(
        "unset message fields decode from zero bytes",
        codecOf[Line],
        Msg(F(3, "label", "a")),
        Line(Point(0, 0), Point(0, 0), "a"),
        Some("1a 01 61")
      ),
      both("the Customer of design 8.1", customer, customerMessage),
      both(
        "the Customer of design 8.1 at its zero values",
        Shop.Customer(0L, "", None, Nil, Map.empty, Shop.Contact.NoContact, Tier.Free, Instant.EPOCH),
        Msg(F(6, "contact", Msg(F(3, "no_contact", Msg()))), F(10, "since", Msg())),
        Some("32 02 1a 00 52 00")
      )
    ),
    suite("optional scalars, enums and messages")(
      both("absent", Optionals(None, None, None, None, Maybe.absent, Maybe.absent), Msg(), Some("")),
      both(
        "present at zero",
        Optionals(Some(0), Some(""), Some(Point(0, 0)), Some(Tier.Free), Maybe.present(0.0), Maybe.present(false)),
        Msg(
          F(1, "int", 0),
          F(2, "string", ""),
          F(3, "point", Msg()),
          F(4, "tier", En("TIER_FREE", 0)),
          F(5, "double", 0.0),
          F(6, "flag", false)
        ),
        Some("08 00 12 00 1a 00 20 00 29 00 00 00 00 00 00 00 00 30 00")
      ),
      both(
        "present",
        Optionals(Some(-7), Some("x"), Some(Point(1, -1)), Some(Tier.Pro), Maybe.present(-0.0), Maybe.present(true)),
        Msg(
          F(1, "int", -7),
          F(2, "string", "x"),
          F(3, "point", Msg(F(1, "x", 1), F(2, "y", -1))),
          F(4, "tier", En("TIER_PRO", 1)),
          F(5, "double", -0.0),
          F(6, "flag", true)
        )
      )
    ),
    suite("repeated fields: packed scalars of each width, strings, bytes and messages")(
      both(
        "empty",
        Repeated(Nil, Vector.empty, Chunk.empty, Nil, Nil, Array.empty, Nil, Nil, Nil, Nil, Nil),
        Msg(),
        Some("")
      ),
      both(
        "with zero elements",
        Repeated(
          bools = List(true, false),
          ints = Vector(0, -1, Int.MaxValue),
          longs = Chunk(Long.MinValue, 0L, 1L),
          chars = List('a', '\u0000', '\uffff'),
          shorts = List[Short](-1, 300),
          floats = Array(-0.0f, 1.5f, Float.NaN),
          doubles = List(0.0, Double.NaN, -2.5),
          tiers = List(Tier.Pro, Tier.Free),
          strings = List("", "a"),
          blobs = List(Chunk.empty, Chunk[Byte](1, 2)),
          points = List(Point(0, 0), Point(1, 2))
        ),
        Msg(
          F(1, "bools", Rep(true, false)),
          F(2, "ints", Rep(0, -1, Int.MaxValue)),
          F(3, "longs", Rep(Long.MinValue, 0L, 1L)),
          F(4, "chars", Rep(0x61, 0, 0xffff)),
          F(5, "shorts", Rep(-1, 300)),
          F(6, "floats", Rep(-0.0f, 1.5f, Float.NaN)),
          F(7, "doubles", Rep(0.0, Double.NaN, -2.5)),
          F(8, "tiers", Rep(En("TIER_PRO", 1), En("TIER_FREE", 0))),
          F(9, "strings", Rep("", "a")),
          F(10, "blobs", Rep(Bytes(""), Bytes("01 02"))),
          F(11, "points", Rep(Msg(), Msg(F(1, "x", 1), F(2, "y", 2))))
        )
      )
    ),
    suite("map<> fields with each key family")(
      both(
        "zero keys and values, and an empty message value",
        Keyed(
          byInt = Map(0 -> ""),
          byLong = Map(0L -> 0),
          byBool = Map(false -> 0.0),
          byString = Map("" -> Point(0, 0)),
          byChar = Map('\u0000' -> 0L),
          byUuid = Map(new UUID(0L, 0L) -> false),
          byDay = Map(DayOfWeek.MONDAY -> ""),
          byShort = Map((0: Short) -> Tier.Free)
        ),
        Msg(
          F(1, "by_int", Rep(entry(0, ""))),
          F(2, "by_long", Rep(entry(0L, 0))),
          F(3, "by_bool", Rep(entry(false, 0.0))),
          F(4, "by_string", Rep(entry("", Msg()))),
          F(5, "by_char", Rep(entry(0, 0L))),
          F(6, "by_uuid", Rep(entry("00000000-0000-0000-0000-000000000000", false))),
          F(7, "by_day", Rep(entry(1, ""))),
          F(8, "by_short", Rep(entry(0, En("TIER_FREE", 0))))
        ),
        Some(
          "0a 04 08 00 12 00 12 04 08 00 10 00 1a 0b 08 00 11 00 00 00 00 00 00 00 00 22 04 0a 00 12 00 " +
            "2a 04 08 00 10 00 32 28 0a 24 30 30 30 30 30 30 30 30 2d 30 30 30 30 2d 30 30 30 30 2d 30 30 30 30 " +
            "2d 30 30 30 30 30 30 30 30 30 30 30 30 10 00 3a 04 08 01 12 00 42 04 08 00 10 00"
        )
      ),
      both(
        "non-zero keys and values",
        Keyed(
          byInt = Map(-1 -> "m", Int.MaxValue -> "max"),
          byLong = Map(Long.MinValue -> -1),
          byBool = Map(true -> -0.0, false -> 1.5),
          byString = Map("p" -> Point(1, 2)),
          byChar = Map('\uffff' -> Long.MaxValue),
          byUuid = Map(UUID.fromString("123e4567-e89b-12d3-a456-426614174000") -> true),
          byDay = Map(DayOfWeek.SUNDAY -> "sun"),
          byShort = Map((-300: Short) -> Tier.Pro)
        ),
        Msg(
          F(1, "by_int", Rep(entry(-1, "m"), entry(Int.MaxValue, "max"))),
          F(2, "by_long", Rep(entry(Long.MinValue, -1))),
          F(3, "by_bool", Rep(entry(true, -0.0), entry(false, 1.5))),
          F(4, "by_string", Rep(entry("p", Msg(F(1, "x", 1), F(2, "y", 2))))),
          F(5, "by_char", Rep(entry(0xffff, Long.MaxValue))),
          F(6, "by_uuid", Rep(entry("123e4567-e89b-12d3-a456-426614174000", true))),
          F(7, "by_day", Rep(entry(7, "sun"))),
          F(8, "by_short", Rep(entry(-300, En("TIER_PRO", 1))))
        )
      ),
      both(
        "a map<> entry that protobuf-java builds with only its key",
        Scores(Map("a" -> Nil)),
        Msg(F(1, "m", Rep(Msg(F(1, "key", "a"))))),
        Some("0a 05 0a 01 61 12 00")
      )
    ),
    suite("a map<> field that the map rule renamed")(
      test("protoc names field 1 cache_2, with the entry type Cache2Entry of the top-level CacheEntry") {
        ZIO.attemptBlocking {
          val field = rootOf(codecOf[Caching.Cache]).findFieldByNumber(1)
          assertTrue(
            field.getName == "cache_2",
            field.isMapField,
            field.getMessageType.getName == "Cache2Entry",
            field.getMessageType.findFieldByNumber(2).getMessageType.getFullName == "interop.v1.CacheEntry"
          )
        }
      },
      both(
        "Cache(cache: Map[String, CacheEntry])",
        Caching.Cache(Map("a" -> Caching.CacheEntry(3), "" -> Caching.CacheEntry(0))),
        Msg(F(1, "cache_2", Rep(entry("a", Msg(F(1, "hits", 3))), entry("", Msg()))))
      )
    ),
    suite("declared <Map>Entry messages")(
      both(
        "zero keys and values",
        Declared(Map(0.0 -> ""), Map(Point(0, 0) -> 0), Map(Tier.Free -> Point(0, 0)), Map(Instant.EPOCH -> "")),
        Msg(
          F(1, "by_double", Rep(Msg())),
          F(2, "by_point", Rep(Msg(F(1, "key", Msg())))),
          F(3, "by_tier", Rep(Msg(F(2, "value", Msg())))),
          F(4, "by_instant", Rep(Msg(F(1, "key", Msg()))))
        ),
        Some("0a 00 12 02 0a 00 1a 02 12 00 22 02 0a 00")
      ),
      both(
        "non-zero keys and values",
        Declared(
          Map(1.5                       -> "a", -0.0 -> "z"),
          Map(Point(1, 2)               -> 3),
          Map(Tier.Pro                  -> Point(1, 0)),
          Map(Instant.ofEpochSecond(7L) -> "seven")
        ),
        Msg(
          F(1, "by_double", Rep(entry(1.5, "a"), entry(-0.0, "z"))),
          F(2, "by_point", Rep(entry(Msg(F(1, "x", 1), F(2, "y", 2)), 3))),
          F(3, "by_tier", Rep(entry(En("TIER_PRO", 1), Msg(F(1, "x", 1))))),
          F(4, "by_instant", Rep(entry(Msg(F(1, "seconds", 7L)), "seven")))
        )
      ),
      fromJavaOnly(
        "unset message keys and values decode from zero bytes, unset scalar keys take their zero values",
        codecOf[Declared],
        Msg(
          F(1, "by_double", Rep(Msg(F(2, "value", "v")))),
          F(2, "by_point", Rep(Msg(F(2, "value", 5)))),
          F(3, "by_tier", Rep(Msg(F(1, "key", En("TIER_PRO", 1))))),
          F(4, "by_instant", Rep(Msg(F(2, "value", "epoch"))))
        ),
        Declared(Map(0.0 -> "v"), Map(Point(0, 0) -> 5), Map(Tier.Pro -> Point(0, 0)), Map(Instant.EPOCH -> "epoch")),
        Some("0a 03 12 01 76 12 02 10 05 1a 02 08 01 22 07 12 05 65 70 6f 63 68")
      )
    ),
    suite("oneofs with message cases and empty cases")(
      both(
        "a message case",
        Shop.Contact.Email("a@b.c"): Shop.Contact,
        Msg(F(1, "email", Msg(F(1, "address", "a@b.c"))))
      ),
      both("a message case at zero", Shop.Contact.Phone(""): Shop.Contact, Msg(F(2, "phone", Msg())), Some("12 00")),
      both("an empty case", Shop.Contact.NoContact: Shop.Contact, Msg(F(3, "no_contact", Msg())), Some("1a 00")),
      both("a case class member", Payment.Card("4111"): Payment, Msg(F(1, "card", Msg(F(1, "number", "4111"))))),
      both(
        "a member with an overridden number",
        Payment.Cash(250L): Payment,
        Msg(F(7, "cash", Msg(F(1, "cents", 250L)))),
        Some("3a 03 08 fa 01")
      ),
      both("a case object member", Payment.Free: Payment, Msg(F(3, "free", Msg())), Some("1a 00"))
    ),
    suite("oneof members at zero")(
      both("Either Left(0)", Left(0): Either[Int, String], Msg(F(1, "left", 0)), Some("08 00")),
      both("Either Right(\"\")", Right(""): Either[Int, String], Msg(F(2, "right", "")), Some("12 00")),
      both("Either Left(-1)", Left(-1): Either[Int, String], Msg(F(1, "left", -1))),
      bothWith[Int | String]("the union 0: Int | String", unionCodec, 0, Msg(F(2, "int", 0)), Some("10 00")),
      bothWith[Int | String]("the union \"\": Int | String", unionCodec, "", Msg(F(1, "string", "")), Some("0a 00")),
      both("the enum-typed member Shape.A", Shape.A: Shape, Msg(F(2, "named", En("NAMED_A", 0))), Some("10 00")),
      both("the enum-typed member Shape.B", Shape.B: Shape, Msg(F(2, "named", En("NAMED_B", 1))), Some("10 01")),
      both("a message member at zero", Shape.Circle(0.0): Shape, Msg(F(1, "circle", Msg())), Some("0a 00"))
    ),
    suite("enums with overridden numbers")(
      both(
        "overridden, flattened and negative numbers",
        Enums(Level.High, Pet.Dog, Tone.Orange, Op.`-`),
        Msg(
          F(1, "level", En("LEVEL_HIGH", 5)),
          F(2, "pet", En("PET_DOG", 9)),
          F(3, "tone", En("TONE_ORANGE", 1)),
          F(4, "op", En("OP_FIELD_NEG_2147483648", Int.MinValue))
        ),
        Some("08 05 10 09 18 01 20 80 80 80 80 f8 ff ff ff ff 01")
      ),
      both(
        "the values numbered 0",
        Enums(Level.Low, Pet.Cat, Tone.Red, Op.Minus),
        Msg(
          F(1, "level", En("LEVEL_LOW", 0)),
          F(2, "pet", En("PET_CAT", 0)),
          F(3, "tone", En("TONE_RED", 0)),
          F(4, "op", En("OP_MINUS", 0))
        ),
        Some("")
      ),
      both(
        "default numbers after an override, and -1",
        Enums(Level.Mid, Pet.Cat, Tone.Blue, Op.`+`),
        Msg(F(1, "level", En("LEVEL_MID", 2)), F(3, "tone", En("TONE_BLUE", 2)), F(4, "op", En("OP_FIELD_NEG_1", -1))),
        Some("08 02 18 02 20 ff ff ff ff ff ff ff ff ff 01")
      ),
      both("the root Level.High", Level.High, Msg(F(1, "value", En("LEVEL_HIGH", 5))), Some("08 05")),
      both(
        "the root Op.+, numbered -1",
        Op.`+`,
        Msg(F(1, "value", En("OP_FIELD_NEG_1", -1))),
        Some("08 ff ff ff ff ff ff ff ff ff 01")
      ),
      both(
        "the root Op.-, numbered Int.MinValue",
        Op.`-`,
        Msg(F(1, "value", En("OP_FIELD_NEG_2147483648", Int.MinValue))),
        Some("08 80 80 80 80 f8 ff ff ff ff 01")
      ),
      both(
        "packed Op values",
        Ops(List(Op.Minus, Op.`+`, Op.`-`)),
        Msg(F(1, "ops", Rep(En("OP_MINUS", 0), En("OP_FIELD_NEG_1", -1), En("OP_FIELD_NEG_2147483648", Int.MinValue)))),
        Some("0a 15 00 ff ff ff ff ff ff ff ff ff 01 80 80 80 80 f8 ff ff ff ff 01")
      )
    ),
    suite("value wrappers and recursion")(
      both(
        "every wrapper shape of 4.8 absent or empty",
        Nested(None, None, Nil, Nil, Nil, Map.empty, Map.empty, Right("")),
        Msg(F(8, "either_opt", Msg(F(2, "right", "")))),
        Some("42 02 12 00")
      ),
      both(
        "every wrapper shape of 4.8 holding empty values",
        Nested(
          Some(None),
          Some(Nil),
          List(Some(0), None),
          List(Nil, List(1)),
          List(Map.empty, Map("a" -> 0)),
          Map("k" -> Nil, "j" -> List(-1)),
          Map(0.0 -> "", 2.0  -> "two"),
          Left(None)
        ),
        Msg(
          F(1, "opt_opt", Msg()),
          F(2, "opt_list", Msg()),
          F(3, "list_opt", Rep(Msg(F(1, "value", 0)), Msg())),
          F(4, "list_list", Rep(Msg(), Msg(F(1, "value", Rep(1))))),
          F(5, "list_map", Rep(Msg(), Msg(F(1, "value", Rep(entry("a", 0)))))),
          F(6, "map_list", Rep(entry("k", Msg()), entry("j", Msg(F(1, "value", Rep(-1)))))),
          F(7, "map_double", Rep(Msg(), entry(2.0, "two"))),
          F(8, "either_opt", Msg(F(1, "left", Msg())))
        )
      ),
      both(
        "every wrapper shape of 4.8 holding values",
        Nested(
          Some(Some(0)),
          Some(List(1, 2)),
          List(None),
          List(List(0)),
          List(Map("" -> 1)),
          Map(""   -> List(0, 0)),
          Map(-1.0 -> "m"),
          Left(Some(3))
        ),
        Msg(
          F(1, "opt_opt", Msg(F(1, "value", 0))),
          F(2, "opt_list", Msg(F(1, "value", Rep(1, 2)))),
          F(3, "list_opt", Rep(Msg())),
          F(4, "list_list", Rep(Msg(F(1, "value", Rep(0))))),
          F(5, "list_map", Rep(Msg(F(1, "value", Rep(entry("", 1)))))),
          F(6, "map_list", Rep(entry("", Msg(F(1, "value", Rep(0, 0)))))),
          F(7, "map_double", Rep(entry(-1.0, "m"))),
          F(8, "either_opt", Msg(F(1, "left", Msg(F(1, "value", 3)))))
        )
      ),
      both(
        "Option[Option[Int]] at the root",
        Some(Some(3)): Option[Option[Int]],
        Msg(F(1, "value", Msg(F(1, "value", 3)))),
        Some("0a 02 08 03")
      ),
      both(
        "a recursive tree",
        Tree(1, List(Tree(2, Nil), Tree(0, List(Tree(3, Nil))))),
        Msg(
          F(1, "value", 1),
          F(2, "children", Rep(Msg(F(1, "value", 2)), Msg(F(2, "children", Rep(Msg(F(1, "value", 3)))))))
        )
      ),
      both(
        "a recursive variant",
        Expr.Add(Expr.Lit(1), Expr.Add(Expr.Lit(0), Expr.Lit(-2))): Expr,
        Msg(
          F(
            2,
            "add",
            Msg(
              F(1, "left", Msg(F(1, "lit", Msg(F(1, "value", 1))))),
              F(
                2,
                "right",
                Msg(
                  F(
                    2,
                    "add",
                    Msg(F(1, "left", Msg(F(1, "lit", Msg()))), F(2, "right", Msg(F(1, "lit", Msg(F(1, "value", -2))))))
                  )
                )
              )
            )
          )
        )
      )
    ),
    suite("Timestamp, Duration and Empty")(
      both(
        "before the epoch, and a negative Duration",
        Event(Instant.ofEpochSecond(-1L, 999999999L), Duration.ofSeconds(-2L, 999999999L), ()),
        Msg(
          F(1, "at", Msg(F(1, "seconds", -1L), F(2, "nanos", 999999999))),
          F(2, "took", Msg(F(1, "seconds", -1L), F(2, "nanos", -1))),
          F(3, "done", Msg())
        )
      ),
      both(
        "at zero",
        Event(Instant.EPOCH, Duration.ZERO, ()),
        Msg(F(1, "at", Msg()), F(2, "took", Msg()), F(3, "done", Msg())),
        Some("0a 00 12 00 1a 00")
      ),
      fromJavaOnly(
        "unset well-known-type fields decode from zero bytes",
        codecOf[Event],
        Msg(),
        Event(Instant.EPOCH, Duration.ZERO, ()),
        Some("")
      ),
      test("Google's generated classes parse the codec's Timestamp, Duration and Empty and write them back") {
        ZIO.attemptBlocking {
          val bytes = codecOf[Event].encode(
            Event(Instant.ofEpochSecond(-1L, 999999999L), Duration.ofSeconds(-2L, 999999999L), ())
          )
          val fields                           = UnknownFieldSet.parseFrom(bytes)
          def payload(number: Int): ByteString = fields.getField(number).getLengthDelimitedList.get(0)
          val at                               = GoogleTimestamp.parseFrom(payload(1))
          val took                             = GoogleDuration.parseFrom(payload(2))
          val done                             = GoogleEmpty.parseFrom(payload(3))
          assertTrue(
            fields.asMap.keySet.asScala.map(_.intValue).toSet == Set(1, 2, 3),
            at.getSeconds == -1L,
            at.getNanos == 999999999,
            at.toByteString == payload(1),
            took.getSeconds == -1L,
            took.getNanos == -1,
            took.toByteString == payload(2),
            done == GoogleEmpty.getDefaultInstance,
            done.toByteString == payload(3)
          )
        }
      },
      test("the codec decodes the Timestamp, Duration and Empty of Google's generated classes") {
        ZIO.attemptBlocking {
          val codec   = codecOf[Event]
          val message = build(
            rootOf(codec),
            Msg(
              F(1, "at", Generated(GoogleTimestamp.newBuilder().setSeconds(1700000000L).setNanos(5).build())),
              F(2, "took", Generated(GoogleDuration.newBuilder().setSeconds(-3L).setNanos(-500000000).build())),
              F(3, "done", Generated(GoogleEmpty.getDefaultInstance))
            )
          )
          decodesTo(
            codec.decode(message.toByteArray),
            Event(Instant.ofEpochSecond(1700000000L, 5L), Duration.ofSeconds(-3L, -500000000L), ())
          )
        }
      }
    ),
    suite("DynamicValue")(
      both(
        "a record of a string, a zero, a sequence, a map, a variant and a unit",
        dynamicRecord,
        dynamicRecordMessage
      ),
      both(
        "a sequence of the other primitives",
        dynamicSequence,
        dynamic(33, "sequence_value", Msg(F(1, "elements", Rep(dynamicPrimitives.map(_._2)*))))
      ),
      both(
        "a field, an optional, a repeated element, a map<> value and a declared entry's key",
        Dynamics(int(0), Some(DynamicValue.Null), List(string("a")), Map("k" -> DynamicValue.unit), Map(int(2) -> 3)),
        Msg(
          F(1, "one", dynamic(5, "int_value", 0)),
          F(2, "maybe", dynamic(35, "null_value", Msg())),
          F(3, "many", Rep(dynamic(10, "string_value", "a"))),
          F(4, "by_name", Rep(entry("k", dynamic(1, "unit_value", Msg())))),
          F(5, "by_value", Rep(entry(dynamic(5, "int_value", 2), 3)))
        )
      )
    ),
    suite("root wrappers")(
      googleWrapper("Schema[Int] writes Int32Value", codecOf[Int], List(0, 1, -1, Int.MinValue, Int.MaxValue))(
        Int32Value.of(_),
        bytes => Int32Value.parseFrom(bytes)
      ),
      googleWrapper("Schema[Long] writes Int64Value", codecOf[Long], List(0L, 1L, -1L, Long.MinValue, Long.MaxValue))(
        Int64Value.of(_),
        bytes => Int64Value.parseFrom(bytes)
      ),
      googleWrapper("Schema[String] writes StringValue", codecOf[String], List("", "a", "h\u00e9llo \ud83d\ude00"))(
        StringValue.of(_),
        bytes => StringValue.parseFrom(bytes)
      ),
      googleWrapper("Schema[Boolean] writes BoolValue", codecOf[Boolean], List(false, true))(
        BoolValue.of(_),
        bytes => BoolValue.parseFrom(bytes)
      ),
      googleWrapper(
        "Schema[Float] writes FloatValue",
        codecOf[Float],
        List(0.0f, -0.0f, 1.5f, Float.NaN, Float.NegativeInfinity, Float.MinPositiveValue)
      )(FloatValue.of(_), bytes => FloatValue.parseFrom(bytes)),
      googleWrapper(
        "Schema[Double] writes DoubleValue",
        codecOf[Double],
        List(0.0, -0.0, -2.5, Double.NaN, Double.PositiveInfinity, Double.MaxValue)
      )(DoubleValue.of(_), bytes => DoubleValue.parseFrom(bytes)),
      googleWrapper(
        "Schema[Chunk[Byte]] writes BytesValue",
        codecOf[Chunk[Byte]],
        List(Chunk.empty[Byte], Chunk[Byte](0), Chunk[Byte](1, 2, -1))
      )(chunk => BytesValue.of(ByteString.copyFrom(chunk.toArray)), bytes => BytesValue.parseFrom(bytes)),
      googleWrapper(
        "Schema[Char] writes UInt32Value",
        codecOf[Char],
        List('\u0000', 'A', '\u00e9', '\uffff', '\ud800')
      )(
        char => UInt32Value.of(char.toInt),
        bytes => UInt32Value.parseFrom(bytes)
      ),
      both("Option[Int] None", None: Option[Int], Msg(), Some("")),
      both("Option[Int] Some(0)", Some(0): Option[Int], Msg(F(1, "value", 0)), Some("08 00")),
      both("Option[Point] Some at zero", Some(Point(0, 0)): Option[Point], Msg(F(1, "value", Msg())), Some("0a 00")),
      both("List[String]", List("a", ""), Msg(F(1, "value", Rep("a", ""))), Some("0a 01 61 0a 00")),
      both("Map[String, Int]", Map("k" -> 0), Msg(F(1, "value", Rep(entry("k", 0)))), Some("0a 05 0a 01 6b 10 00")),
      both(
        "Map[Double, String]",
        Map(1.5 -> "a"),
        Msg(F(1, "value", Rep(entry(1.5, "a")))),
        Some("0a 0c 09 00 00 00 00 00 00 f8 3f 12 01 61")
      ),
      both(
        "Instant",
        Instant.ofEpochSecond(1L, 2L),
        Msg(F(1, "value", Msg(F(1, "seconds", 1L), F(2, "nanos", 2)))),
        Some("0a 04 08 01 10 02")
      ),
      both("Unit", (), Msg(F(1, "value", Msg())), Some("0a 00")),
      both("a newtype", Age(5), Msg(F(1, "value", 5)), Some("08 05"))
    ),
    suite("field-id overrides")(
      both(
        "numbers from 1 to 536870911 on both sides of the reserved range, declared out of order",
        Sparse(-1L, "f", 7, true, 9),
        Msg(
          F(536870911, "last", -1L),
          F(1, "first", "f"),
          F(18999, "below", 7),
          F(20000, "above", true),
          F(5, "middle", 9)
        )
      )
    ),
    suite("the ten integer encodings as a field, a packed element, a map<> key and a map<> value")(
      intEncoding(
        "int32",
        ProtobufCodec.int32Codec,
        FieldDescriptor.Type.INT32,
        "10 01 10 ff ff ff ff ff ff ff ff ff 01"
      ),
      intEncoding("sint32", ProtobufCodec.sint32Codec, FieldDescriptor.Type.SINT32, "10 02 10 01"),
      intEncoding("uint32", ProtobufCodec.uint32Codec, FieldDescriptor.Type.UINT32, "10 01 10 ff ff ff ff 0f"),
      intEncoding("fixed32", ProtobufCodec.fixed32Codec, FieldDescriptor.Type.FIXED32, "15 01 00 00 00 15 ff ff ff ff"),
      intEncoding(
        "sfixed32",
        ProtobufCodec.sfixed32Codec,
        FieldDescriptor.Type.SFIXED32,
        "15 01 00 00 00 15 ff ff ff ff"
      ),
      longEncoding(
        "int64",
        ProtobufCodec.int64Codec,
        FieldDescriptor.Type.INT64,
        "10 01 10 ff ff ff ff ff ff ff ff ff 01"
      ),
      longEncoding("sint64", ProtobufCodec.sint64Codec, FieldDescriptor.Type.SINT64, "10 02 10 01"),
      longEncoding(
        "uint64",
        ProtobufCodec.uint64Codec,
        FieldDescriptor.Type.UINT64,
        "10 01 10 ff ff ff ff ff ff ff ff ff 01"
      ),
      longEncoding(
        "fixed64",
        ProtobufCodec.fixed64Codec,
        FieldDescriptor.Type.FIXED64,
        "11 01 00 00 00 00 00 00 00 11 ff ff ff ff ff ff ff ff"
      ),
      longEncoding(
        "sfixed64",
        ProtobufCodec.sfixed64Codec,
        FieldDescriptor.Type.SFIXED64,
        "11 01 00 00 00 00 00 00 00 11 ff ff ff ff ff ff ff ff"
      )
    ),
    suite("the deduplication example of design 8.3")(
      test("protoc's descriptor has Customer and Address for customer, Customer2 and Address2 for referrer") {
        ZIO.attemptBlocking {
          val root     = rootOf(Dedup.codec)
          val customer = root.findFieldByNumber(1).getMessageType
          val referrer = root.findFieldByNumber(2).getMessageType
          val billing  = customer.findFieldByNumber(1).getMessageType
          val billing2 = referrer.findFieldByNumber(1).getMessageType
          assertTrue(
            customer.getName == "Customer",
            billing.getName == "Address",
            billing.findFieldByNumber(1).getName == "zip",
            billing.findFieldByNumber(1).getType == FieldDescriptor.Type.SINT32,
            referrer.getName == "Customer2",
            billing2.getName == "Address2",
            billing2.findFieldByNumber(1).getName == "zip",
            billing2.findFieldByNumber(1).getType == FieldDescriptor.Type.INT32
          )
        }
      },
      bothWith(
        "customer.billing.zip = -1 through sint32 and referrer.billing.zip = -1 through int32",
        Dedup.codec,
        Dedup.Order(Dedup.Customer(Dedup.Address(-1)), Dedup.Customer(Dedup.Address(-1))),
        Msg(
          F(1, "customer", Msg(F(1, "billing", Msg(F(1, "zip", -1))))),
          F(2, "referrer", Msg(F(1, "billing", Msg(F(1, "zip", -1)))))
        ),
        Some("0a 04 0a 02 08 01 12 0d 0a 0b 08 ff ff ff ff ff ff ff ff ff 01")
      )
    ),
    suite("messages merged from several occurrences")(
      merged(
        "scalars keep the last value, messages merge, repeated fields and maps append, a oneof case merges",
        codecOf[Shop.Customer],
        List(
          Msg(
            F(1, "id", 1L),
            F(2, "name", "first"),
            F(3, "address", Msg(F(1, "street", "a"))),
            F(4, "tags", Rep("x")),
            F(5, "scores", Rep(entry("a", 1), entry("b", 2))),
            F(6, "contact", Msg(F(1, "email", Msg(F(1, "address", "e"))))),
            F(7, "tier", En("TIER_PRO", 1)),
            F(10, "since", Msg(F(1, "seconds", 5L)))
          ),
          Msg(
            F(2, "name", "second"),
            F(3, "address", Msg(F(2, "city", "c"))),
            F(4, "tags", Rep("y")),
            F(5, "scores", Rep(entry("b", 3))),
            F(6, "contact", Msg(F(1, "email", Msg()))),
            F(10, "since", Msg(F(2, "nanos", 7)))
          )
        ),
        Shop.Customer(
          1L,
          "second",
          Some(Shop.Address("a", "c")),
          List("x", "y"),
          Map("a" -> 1, "b" -> 3),
          Shop.Contact.Email("e"),
          Tier.Pro,
          Instant.ofEpochSecond(5L, 7L)
        )
      ),
      merged(
        "the last oneof case wins",
        codecOf[Shop.Contact],
        List(
          Msg(F(1, "email", Msg(F(1, "address", "e")))),
          Msg(F(3, "no_contact", Msg())),
          Msg(F(2, "phone", Msg(F(1, "number", "1"))))
        ),
        Shop.Contact.Phone("1"): Shop.Contact
      ),
      merged(
        "a oneof case that another case cleared starts again empty",
        codecOf[Shop.Contact],
        List(Msg(F(1, "email", Msg(F(1, "address", "e")))), Msg(F(3, "no_contact", Msg())), Msg(F(1, "email", Msg()))),
        Shop.Contact.Email(""): Shop.Contact
      ),
      merged(
        "value wrappers merge, a later map<> key replaces its entry, and Either keeps the last case",
        codecOf[Nested],
        List(
          Msg(
            F(1, "opt_opt", Msg(F(1, "value", 5))),
            F(6, "map_list", Rep(entry("k", Msg(F(1, "value", Rep(1)))))),
            F(8, "either_opt", Msg(F(1, "left", Msg(F(1, "value", 1)))))
          ),
          Msg(
            F(1, "opt_opt", Msg()),
            F(6, "map_list", Rep(entry("k", Msg(F(1, "value", Rep(2)))))),
            F(8, "either_opt", Msg(F(2, "right", "r")))
          )
        ),
        Nested(Some(Some(5)), None, Nil, Nil, Nil, Map("k" -> List(2)), Map.empty, Right("r"))
      ),
      merged(
        "packed scalars and repeated messages append",
        codecOf[Repeated],
        List(
          Msg(F(2, "ints", Rep(1, 2)), F(11, "points", Rep(Msg(F(1, "x", 1))))),
          Msg(F(2, "ints", Rep(3)), F(11, "points", Rep(Msg(F(2, "y", 2)))))
        ),
        Repeated(
          Nil,
          Vector(1, 2, 3),
          Chunk.empty,
          Nil,
          Nil,
          Array.empty,
          Nil,
          Nil,
          Nil,
          Nil,
          List(Point(1, 0), Point(0, 2))
        )
      ),
      merged(
        "DynamicValue records append their fields",
        codecOf[DynamicValue],
        List(
          dynamic(31, "record_value", Msg(F(1, "fields", Rep(dynamicField("a", dynamic(5, "int_value", 1)))))),
          dynamic(31, "record_value", Msg(F(1, "fields", Rep(dynamicField("b", dynamic(5, "int_value", 2))))))
        ),
        DynamicValue.Record("a" -> int(1), "b" -> int(2)): DynamicValue
      )
    ),
    suite("unpacked repeated fields")(
      unpacked(
        "one element of every packable type",
        codecOf[Repeated],
        Msg(
          F(1, "bools", Rep(true)),
          F(2, "ints", Rep(1)),
          F(3, "longs", Rep(2L)),
          F(4, "chars", Rep(0x61)),
          F(5, "shorts", Rep(3)),
          F(6, "floats", Rep(1.5f)),
          F(7, "doubles", Rep(2.0)),
          F(8, "tiers", Rep(En("TIER_PRO", 1)))
        ),
        Repeated(
          List(true),
          Vector(1),
          Chunk(2L),
          List('a'),
          List[Short](3),
          Array(1.5f),
          List(2.0),
          List(Tier.Pro),
          Nil,
          Nil,
          Nil
        ),
        "08 01 10 01 18 02 20 61 28 03 35 00 00 c0 3f 39 00 00 00 00 00 00 00 40 40 01"
      ),
      unpacked(
        "several elements, zero and negative ones included",
        codecOf[Repeated],
        Msg(F(2, "ints", Rep(0, -1)), F(8, "tiers", Rep(En("TIER_FREE", 0), En("TIER_PRO", 1)))),
        Repeated(Nil, Vector(0, -1), Chunk.empty, Nil, Nil, Array.empty, Nil, List(Tier.Free, Tier.Pro), Nil, Nil, Nil),
        "10 00 10 ff ff ff ff ff ff ff ff ff 01 40 00 40 01"
      ),
      unpacked(
        "negative enum numbers",
        codecOf[Ops],
        Msg(F(1, "ops", Rep(En("OP_FIELD_NEG_1", -1), En("OP_FIELD_NEG_2147483648", Int.MinValue)))),
        Ops(List(Op.`+`, Op.`-`)),
        "08 ff ff ff ff ff ff ff ff ff 01 08 80 80 80 80 f8 ff ff ff ff 01"
      )
    ),
    suite("a package with a google segment")(
      test("protoc resolves the leading-dot well-known types inside com.google.interop.v1") {
        ZIO.attemptBlocking {
          val root = rootOf(codecOf[Shipment], "com.google.interop.v1")
          assertTrue(
            root.getFullName == "com.google.interop.v1.Shipment",
            root.findFieldByNumber(1).getName == "google",
            root.findFieldByNumber(2).getMessageType.getFullName == "google.protobuf.Timestamp",
            root.findFieldByNumber(3).getMessageType.getFullName == "google.protobuf.Duration"
          )
        }
      },
      bothWith(
        "a field named google next to a Timestamp and a Duration",
        codecOf[Shipment],
        Shipment("g", Instant.ofEpochSecond(1L), Duration.ofMillis(1500L)),
        Msg(
          F(1, "google", "g"),
          F(2, "at", Msg(F(1, "seconds", 1L))),
          F(3, "took", Msg(F(1, "seconds", 1L), F(2, "nanos", 500000000)))
        ),
        None,
        "com.google.interop.v1"
      )
    ),
    suite("nesting limits agree")(
      test("a Node with 100 nested Somes parses in both") {
        ZIO.attemptBlocking {
          val codec  = codecOf[Node]
          val bytes  = codec.encode(nodes(100))
          val parsed = DynamicMessage.parseFrom(rootOf(codec), bytes)
          assertTrue(toHex(parsed.toByteArray) == toHex(bytes)) && decodesTo(codec.decode(bytes), nodes(100))
        }
      },
      test("a Node with 101 nested Somes fails in both") {
        ZIO.attemptBlocking {
          val codec = codecOf[Node]
          val bytes = codec.encode(nodes(101))
          assertTrue(
            javaError(DynamicMessage.parseFrom(rootOf(codec), bytes)) == Some(tooDeep),
            codec.decode(bytes).left.map(_.getMessage) ==
              Left(s"Message nesting exceeds 100 levels at: ${".next.when[Some]" * 100}.next")
          )
        }
      },
      test("100 nested unknown groups parse in both") {
        ZIO.attemptBlocking {
          val codec  = codecOf[Blank]
          val parsed = DynamicMessage.parseFrom(rootOf(codec), groups(100))
          assertTrue(parsed.getUnknownFields.hasField(1), toHex(parsed.toByteArray) == toHex(groups(100))) &&
          decodesTo(codec.decode(groups(100)), Blank())
        }
      },
      test("101 nested unknown groups fail in both") {
        ZIO.attemptBlocking {
          val codec = codecOf[Blank]
          assertTrue(
            javaError(DynamicMessage.parseFrom(rootOf(codec), groups(101))) == Some(tooDeep),
            codec.decode(groups(101)).left.map(_.getMessage) == Left("Message nesting exceeds 100 levels at: .")
          )
        }
      }
    ),
    suite("every GoldenVectors entry replays through protobuf-java")(GoldenVectors.all.map(replay(_))*)
  )
}
