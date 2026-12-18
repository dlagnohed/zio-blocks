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
import zio.blocks.schema._
import zio.blocks.typeid.TypeId
import java.time.{Duration, Instant}
import java.util.UUID

/**
 * The golden `.proto` files: codecs with the exact text that `protoFile`
 * renders for them, written from the rules of design section 8. The JVM and JS
 * runs compare every text with `==` (`ProtoFileSpec`), and the JVM run compiles
 * each with protoc (`ProtocSpec`). The types of each entry live in an object of
 * their own, so names such as `FooEntry` and `Color` repeat across entries.
 */
object ProtoFileGoldens {

  /** `codec.protoFile(packageName)` is `expected`. */
  final case class Golden(name: String, codec: ProtobufCodec[?], packageName: String, expected: String)

  private[this] def golden[A](name: String, expected: String, packageName: String = "shop.v1")(implicit
    schema: Schema[A]
  ): Golden = Golden(name, schema.derive(ProtobufFormat), packageName, expected)

  /** The example of 8.1. */
  object Example {
    case class Address(street: String, city: String)

    sealed trait Contact
    object Contact {
      case class Email(address: String) extends Contact
      case class Phone(number: String)  extends Contact
      case object NoContact             extends Contact
    }

    enum Tier {
      case Free, Pro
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

  /**
   * Roots that are not messages of the file, each in its root wrapper (4.1).
   */
  object Roots {
    case class Point(x: Int, y: Int)
    object Point {
      implicit val schema: Schema[Point] = Schema.derived
    }

    enum Level derives Schema {
      case Low, High
    }

    case class Age(years: Int)
    object Age {
      implicit val typeId: TypeId[Age] = TypeId.of[Age]
      implicit val schema: Schema[Age] = Schema[Int].transform[Age](Age(_), _.years)
    }
  }

  /** Every shape of 4.8 in one record. */
  object Wrapping {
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
  }

  /** Both map forms of 4.6. */
  object MapForms {
    case class Point(x: Int, y: Int)

    case class Maps(byName: Map[String, Int], byPoint: Map[Point, String], byFlag: Map[Boolean, Point])
    object Maps {
      implicit val schema: Schema[Maps] = Schema.derived
    }
  }

  /**
   * Union types: one at the root, and two in one file, which become `Union` and
   * `Union2`.
   */
  object Unions {
    val union: Schema[Int | String] = Schema.derived

    case class Choices(a: Int | String, b: Long | Boolean)
    object Choices {
      implicit val schema: Schema[Choices] = Schema.derived
    }
  }

  /** A `oneof` with a message member and an enum-typed member. */
  object EnumMember {
    sealed trait Shape
    object Shape {
      case class Circle(radius: Double) extends Shape
      sealed trait Named                extends Shape
      case object A                     extends Named
      case object B                     extends Named

      implicit val schema: Schema[Shape] = Schema.derived
    }
  }

  /** Recursive records and a recursive variant. */
  object Recursion {
    case class Tree(value: Int, children: List[Tree])
    object Tree {
      implicit val schema: Schema[Tree] = Schema.derived
    }

    case class Node(next: Option[Node])
    object Node {
      implicit val schema: Schema[Node] = Schema.derived
    }

    sealed trait Expr
    object Expr {
      case class Lit(value: Int)              extends Expr
      case class Add(left: Expr, right: Expr) extends Expr

      implicit val schema: Schema[Expr] = Schema.derived
    }

    case class Forest(trees: List[Tree], chain: Node, expr: Expr)
    object Forest {
      implicit val schema: Schema[Forest] = Schema.derived
    }
  }

  /** Generic types, named by their type arguments (8.2). */
  object Generics {
    case class Box[A](value: A)

    case class Pair[A, B](first: A, second: B)

    case class Boxes(a: Box[Int], b: Box[String], c: Box[List[Int]], d: Pair[String, Box[Int]])
    object Boxes {
      implicit val schema: Schema[Boxes] = Schema.derived
    }
  }

  /**
   * The example of 8.3, derived with the `sint32` override of
   * `customer.billing.zip`.
   */
  object DedupOverride {
    case class Address(zip: Int)
    object Address {
      implicit val schema: Schema[Address] = Schema.derived
    }

    case class Customer(billing: Address)
    object Customer {
      implicit val schema: Schema[Customer] = Schema.derived
    }

    case class Order(customer: Customer, referrer: Customer)
    object Order extends CompanionOptics[Order] {
      implicit val schema: Schema[Order] = Schema.derived
      val customerZip: Lens[Order, Int]  = $(_.customer.billing.zip)
    }

    val codec: ProtobufCodec[Order] =
      Order.schema.deriving(ProtobufCodecDeriver).instance(Order.customerZip, ProtobufCodec.sint32Codec).derive
  }

  /**
   * The example of 8.3 without the override: both `Customer` codecs fall into
   * one class.
   */
  object DedupPlain {
    case class Address(zip: Int)

    case class Customer(billing: Address)

    case class Order(customer: Customer, referrer: Customer)
    object Order {
      implicit val schema: Schema[Order] = Schema.derived
    }
  }

  /**
   * A root wrapper and a value wrapper of `Option[Node]`, which share one
   * `OptionNodeValue` (8.3).
   */
  object SharedWrapper {
    case class Node(next: List[Option[Node]])
    object Node {
      implicit val schema: Schema[Node] = Schema.derived
    }
  }

  /**
   * A recursive variant that is derived once per field and per re-entry (9.5),
   * merged into one message.
   */
  object Rederived {
    sealed trait Expr
    object Expr {
      case class Lit(value: Int)              extends Expr
      case class Add(left: Expr, right: Expr) extends Expr

      implicit val schema: Schema[Expr] = Schema.derived
    }

    case class Twice(first: Expr, second: Expr)
    object Twice {
      implicit val schema: Schema[Twice] = Schema.derived
    }
  }

  object NoImports {
    case class Plain(id: Int, name: String)
    object Plain {
      implicit val schema: Schema[Plain] = Schema.derived
    }
  }

  /**
   * `Timestamp` in every position: a field, `optional`, `repeated` and a
   * `map<>` value.
   */
  object TimestampImport {
    case class Stamped(at: Instant, maybe: Option[Instant], all: List[Instant], byName: Map[String, Instant])
    object Stamped {
      implicit val schema: Schema[Stamped] = Schema.derived
    }
  }

  /** `Duration` as a field and as the key of a declared entry. */
  object DurationImport {
    case class Timed(took: Duration, laps: Map[Duration, Int])
    object Timed {
      implicit val schema: Schema[Timed] = Schema.derived
    }
  }

  object EmptyImport {
    case class Signal(ping: Unit)
    object Signal {
      implicit val schema: Schema[Signal] = Schema.derived
    }
  }

  object AllImports {
    case class Event(at: Instant, took: Duration, done: Unit)
    object Event {
      implicit val schema: Schema[Event] = Schema.derived
    }
  }

  /**
   * Field names and a message name that are keywords of the proto language
   * (8.2).
   */
  object Keywords {
    case class Optional(value: Int)

    case class Reserved(
      map: Int,
      optional: Optional,
      message: String,
      option: Boolean,
      oneof: Long,
      syntax: Double,
      repeated: Float,
      reserved: Int,
      `package`: Int,
      `import`: Int,
      `enum`: Int,
      to: Int,
      max: Int,
      `true`: Boolean,
      inf: Double
    )
    object Reserved {
      implicit val schema: Schema[Reserved] = Schema.derived
    }
  }

  /**
   * Names that are equal after `SnakeCase`, including the second name's JSON
   * name and the first suffix.
   */
  object ExactClash {
    case class Clash(fooBar: Int, foo_bar: Int, fooBar2: Int)
    object Clash {
      implicit val schema: Schema[Clash] = Schema.derived
    }
  }

  /** Names that differ but whose default JSON names are equal. */
  object JsonClash {
    case class Names(fooBar: Int, foo_Bar: Int, `a 1`: Int, a1: Int)
    object Names {
      implicit val schema: Schema[Names] = Schema.derived
    }
  }

  /** A case named `Value`, whose member would be named like the `oneof`. */
  object CaseNamedValue {
    sealed trait Reading
    object Reading {
      case class Value(amount: Int) extends Reading
      case object Missing           extends Reading

      implicit val schema: Schema[Reading] = Schema.derived
    }
  }

  /** Enum cases whose parts after the prefix have the same PascalCase key. */
  object UnderscoreCases {
    enum Kind derives Schema {
      case MyField, My_Field
    }
  }

  /** Two enums with a case `Red`, which the prefix keeps apart. */
  object EnumPrefixes {
    enum Light {
      case Red, Green
    }

    enum Paint {
      case Red, Blue
    }

    case class Palette(light: Light, paint: Paint)
    object Palette {
      implicit val schema: Schema[Palette] = Schema.derived
    }
  }

  /** Leaves of two nested enumerations with the same case name. */
  object FlattenedLeaves {
    sealed trait Color
    object Color {
      sealed trait Warm extends Color
      object Warm {
        case object Red    extends Warm
        case object Orange extends Warm
      }

      sealed trait Cool extends Color
      object Cool {
        case object Red  extends Cool
        case object Blue extends Cool
      }

      implicit val schema: Schema[Color] = Schema.derived
    }
  }

  /**
   * A second `Red` whose first suffix, `COLOR_RED_2`, has the PascalCase key of
   * `COLOR_RED2`.
   */
  object PascalSuffix {
    sealed trait Color
    object Color {
      sealed trait Warm extends Color
      object Warm {
        case object Red  extends Warm
        case object Red2 extends Warm
      }

      sealed trait Cool extends Color
      object Cool {
        case object Red extends Cool
      }

      implicit val schema: Schema[Color] = Schema.derived
    }
  }

  object FieldSuffix {
    enum Field derives Schema {
      case MyField2, MyField, My_Field
    }
  }

  /**
   * Cases whose parts differ only in leading underscores, which protoc's key
   * ignores.
   */
  object LeadingUnderscore {
    enum Color derives Schema {
      case _Foo, Foo
    }
  }

  /** A non-ASCII first letter, which the field rule turns into `_`. */
  object NonAsciiCase {
    enum Pastry derives Schema {
      case Éclair, Clair
    }
  }

  /**
   * Case names with no ASCII letter or digit, numbered -1 and `Int.MinValue`.
   */
  object NegativeNumbers {
    enum Op derives Schema {
      case Minus
      @Modifier.config("protobuf.field-id", "-1")
      case `+`
      @Modifier.config("protobuf.field-id", "-2147483648")
      case `-`
    }
  }

  /**
   * The value numbered 0 comes first, then the others in declaration order
   * (5.2).
   */
  object EnumNumbers {
    enum Level {
      @Modifier.config("protobuf.field-id", "1")
      case Low
      @Modifier.config("protobuf.field-id", "0")
      case Unknown
      @Modifier.config("protobuf.field-id", "7")
      case High
    }

    case class Gauge(level: Level, levels: List[Level])
    object Gauge {
      implicit val schema: Schema[Gauge] = Schema.derived
    }
  }

  /**
   * A message named like a value of an enum that comes later: the value takes
   * the suffix.
   */
  object SharedTable {
    case class COLOR_RED(x: Int)

    enum Color {
      case Red, Green
    }

    case class Paint(red: COLOR_RED, color: Color)
    object Paint {
      implicit val schema: Schema[Paint] = Schema.derived
    }
  }

  /**
   * Two enums named `Tier`: the second is `Tier2`, and its values take the
   * prefix of its final name.
   */
  object EnumRenamed {
    object Old {
      enum Tier {
        case Free, Pro
      }
    }

    object New {
      enum Tier {
        case Free, Gold
      }
    }

    case class Plans(old: Old.Tier, current: New.Tier)
    object Plans {
      implicit val schema: Schema[Plans] = Schema.derived
    }
  }

  /**
   * A user type that comes first takes the name `DynamicRecord`, so the
   * family's message is `DynamicRecord2`.
   */
  object FamilyNames {
    case class DynamicRecord(x: Int)

    case class Holder(rec: DynamicRecord, dv: DynamicValue)
    object Holder {
      implicit val schema: Schema[Holder] = Schema.derived
    }
  }

  /**
   * Types named like the messages the generator makes, which never merge with
   * them.
   */
  object GeneratedNames {
    case class IntValue(value: Int)

    case class OptionIntValue(value: Option[Int])

    case class Holder(a: IntValue, b: List[Option[Int]], c: OptionIntValue)
    object Holder {
      implicit val schema: Schema[Holder] = Schema.derived
    }
  }

  /**
   * Backticked names with spaces, symbols, non-ASCII letters and leading
   * digits.
   */
  object Backticks {
    case class `Weird Type`(x: Int)

    case class `3D`(x: Int)

    case class `Über Typ`(x: Int)

    case class Odd(
      `first name`: String,
      `e-mail`: String,
      `a+b`: Int,
      `ünïcode`: Int,
      `2fa`: Boolean,
      `!`: Int,
      `Größe`: Int,
      weird: `Weird Type`,
      solid: `3D`,
      über: `Über Typ`
    )
    object Odd {
      implicit val schema: Schema[Odd] = Schema.derived
    }
  }

  /**
   * The entry type `CacheEntry` of `cache` would hide the top-level
   * `CacheEntry`.
   */
  object CacheMap {
    case class CacheEntry(hits: Int)

    case class Cache(cache: Map[String, CacheEntry])
    object Cache {
      implicit val schema: Schema[Cache] = Schema.derived
    }
  }

  object StatsRecord {
    case class LogEntry(line: String)

    case class Stats(log: Map[String, Int], last: LogEntry)
    object Stats {
      implicit val schema: Schema[Stats] = Schema.derived
    }
  }

  object StatsEnum {
    enum LogEntry {
      case Info, Warn
    }

    case class Stats(log: Map[String, Int], last: LogEntry)
    object Stats {
      implicit val schema: Schema[Stats] = Schema.derived
    }
  }

  /** The entry type of `foo` would hide the value type of `bar`. */
  object PairMaps {
    case class FooEntry(x: Int)

    case class Pair(foo: Map[String, Int], bar: Map[String, FooEntry])
    object Pair {
      implicit val schema: Schema[Pair] = Schema.derived
    }
  }

  /** Two `map<>` fields whose entry types would both be `FooEntry`. */
  object TwinMaps {
    case class Twin(foo: Map[String, Int], _foo: Map[String, Int])
    object Twin {
      implicit val schema: Schema[Twin] = Schema.derived
    }
  }

  /**
   * A `map<>` field whose entry type would be the declared entry of another
   * field.
   */
  object MixedMaps {
    case class Mixed(byDouble: Map[Double, String], mapDoubleString: Map[String, Int])
    object Mixed {
      implicit val schema: Schema[Mixed] = Schema.derived
    }
  }

  /** The map rule in a value wrapper, whose field is `value`. */
  object WrapperMap {
    case class ValueEntry(v: Int)

    case class Holder(maps: List[Map[String, ValueEntry]])
    object Holder {
      implicit val schema: Schema[Holder] = Schema.derived
    }
  }

  /**
   * A message named like the entry type of its own `map<>` field, which it
   * refers to.
   */
  object SelfEntry {
    case class FooEntry(foo: Map[String, Int], next: Option[FooEntry])
    object FooEntry {
      implicit val schema: Schema[FooEntry] = Schema.derived
    }
  }

  /**
   * The same name, but the message does not refer to itself, so nothing is
   * hidden.
   */
  object PlainEntry {
    case class FooEntry(foo: Map[String, Int])
    object FooEntry {
      implicit val schema: Schema[FooEntry] = Schema.derived
    }
  }

  /**
   * An entry type hides names only inside its own message: `A` does not refer
   * to `ScoresEntry`.
   */
  object OtherScope {
    case class ScoresEntry(n: Int)

    case class A(scores: Map[String, Int])

    case class Root(a: A, b: ScoresEntry)
    object Root {
      implicit val schema: Schema[Root] = Schema.derived
    }
  }

  /**
   * A `Timestamp` field next to a field named `google`, for packages with a
   * `google` segment.
   */
  object GooglePackage {
    case class Shipment(google: String, at: Instant)
    object Shipment {
      implicit val schema: Schema[Shipment] = Schema.derived
    }
  }

  object KeywordPackage {
    case class Ping(id: Int)
    object Ping {
      implicit val schema: Schema[Ping] = Schema.derived
    }
  }

  /** A message named `Timestamp` in the empty package, next to Google's. */
  object EmptyPackage {
    case class Timestamp(at: Instant, label: String)
    object Timestamp {
      implicit val schema: Schema[Timestamp] = Schema.derived
    }
  }

  val shapes: List[Golden] = List(
    golden[Example.Customer](
      "the example of 8.1",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/timestamp.proto";
         |
         |message Customer {
         |  int64 id = 1;
         |  string name = 2;
         |  optional Address address = 3;
         |  repeated string tags = 4;
         |  map<string, int32> scores = 5;
         |  Contact contact = 6;
         |  Tier tier = 7;
         |  .google.protobuf.Timestamp since = 10;
         |}
         |
         |message Address {
         |  string street = 1;
         |  string city = 2;
         |}
         |
         |message Contact {
         |  oneof value {
         |    Email email = 1;
         |    Phone phone = 2;
         |    NoContact no_contact = 3;
         |  }
         |}
         |
         |message Email {
         |  string address = 1;
         |}
         |
         |message Phone {
         |  string number = 1;
         |}
         |
         |message NoContact {}
         |
         |enum Tier {
         |  TIER_FREE = 0;
         |  TIER_PRO = 1;
         |}
         |""".stripMargin
    ),
    golden[Wrapping.Nested](
      "every shape of 4.8",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Nested {
         |  optional OptionIntValue opt_opt = 1;
         |  optional ListIntValue opt_list = 2;
         |  repeated OptionIntValue list_opt = 3;
         |  repeated ListIntValue list_list = 4;
         |  repeated MapStringIntValue list_map = 5;
         |  map<string, ListIntValue> map_list = 6;
         |  repeated MapDoubleStringEntry map_double = 7;
         |  EitherOptionIntString either_opt = 8;
         |}
         |
         |message OptionIntValue {
         |  optional int32 value = 1;
         |}
         |
         |message ListIntValue {
         |  repeated int32 value = 1;
         |}
         |
         |message MapStringIntValue {
         |  map<string, int32> value = 1;
         |}
         |
         |message MapDoubleStringEntry {
         |  double key = 1;
         |  string value = 2;
         |}
         |
         |message EitherOptionIntString {
         |  oneof value {
         |    OptionIntValue left = 1;
         |    string right = 2;
         |  }
         |}
         |""".stripMargin
    ),
    golden[MapForms.Maps](
      "both map forms",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Maps {
         |  map<string, int32> by_name = 1;
         |  repeated MapPointStringEntry by_point = 2;
         |  map<bool, Point> by_flag = 3;
         |}
         |
         |message MapPointStringEntry {
         |  Point key = 1;
         |  string value = 2;
         |}
         |
         |message Point {
         |  int32 x = 1;
         |  int32 y = 2;
         |}
         |""".stripMargin
    ),
    golden[Either[Int, String]](
      "an Either at the root",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message EitherIntString {
         |  oneof value {
         |    int32 left = 1;
         |    string right = 2;
         |  }
         |}
         |""".stripMargin
    ),
    golden[Int | String](
      "a union at the root",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Union {
         |  oneof value {
         |    string string = 1;
         |    int32 int = 2;
         |  }
         |}
         |""".stripMargin
    )(using Unions.union),
    golden[Unions.Choices](
      "two unions in one file",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Choices {
         |  Union a = 1;
         |  Union2 b = 2;
         |}
         |
         |message Union {
         |  oneof value {
         |    string string = 1;
         |    int32 int = 2;
         |  }
         |}
         |
         |message Union2 {
         |  oneof value {
         |    bool boolean = 1;
         |    int64 long = 2;
         |  }
         |}
         |""".stripMargin
    ),
    golden[EnumMember.Shape](
      "a oneof with an enum-typed member",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Shape {
         |  oneof value {
         |    Circle circle = 1;
         |    Named named = 2;
         |  }
         |}
         |
         |message Circle {
         |  double radius = 1;
         |}
         |
         |enum Named {
         |  NAMED_A = 0;
         |  NAMED_B = 1;
         |}
         |""".stripMargin
    ),
    golden[DynamicValue](
      "the DynamicValue family",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/duration.proto";
         |import "google/protobuf/empty.proto";
         |import "google/protobuf/timestamp.proto";
         |
         |message DynamicValue {
         |  oneof value {
         |    .google.protobuf.Empty unit_value = 1;
         |    bool boolean_value = 2;
         |    int32 byte_value = 3;
         |    int32 short_value = 4;
         |    int32 int_value = 5;
         |    int64 long_value = 6;
         |    float float_value = 7;
         |    double double_value = 8;
         |    uint32 char_value = 9;
         |    string string_value = 10;
         |    string big_int_value = 11;
         |    string big_decimal_value = 12;
         |    int32 day_of_week_value = 13;
         |    .google.protobuf.Duration duration_value = 14;
         |    .google.protobuf.Timestamp instant_value = 15;
         |    string local_date_value = 16;
         |    string local_date_time_value = 17;
         |    string local_time_value = 18;
         |    int32 month_value = 19;
         |    string month_day_value = 20;
         |    string offset_date_time_value = 21;
         |    string offset_time_value = 22;
         |    string period_value = 23;
         |    int32 year_value = 24;
         |    string year_month_value = 25;
         |    string zone_id_value = 26;
         |    int32 zone_offset_value = 27;
         |    string zoned_date_time_value = 28;
         |    string currency_value = 29;
         |    string uuid_value = 30;
         |    DynamicRecord record_value = 31;
         |    DynamicVariant variant_value = 32;
         |    DynamicSequence sequence_value = 33;
         |    DynamicMap map_value = 34;
         |    .google.protobuf.Empty null_value = 35;
         |  }
         |}
         |
         |message DynamicRecord {
         |  repeated DynamicField fields = 1;
         |}
         |
         |message DynamicField {
         |  string name = 1;
         |  DynamicValue value = 2;
         |}
         |
         |message DynamicVariant {
         |  string case_name = 1;
         |  DynamicValue value = 2;
         |}
         |
         |message DynamicSequence {
         |  repeated DynamicValue elements = 1;
         |}
         |
         |message DynamicMap {
         |  repeated DynamicEntry entries = 1;
         |}
         |
         |message DynamicEntry {
         |  DynamicValue key = 1;
         |  DynamicValue value = 2;
         |}
         |""".stripMargin
    ),
    golden[Recursion.Forest](
      "recursive records and a recursive variant",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Forest {
         |  repeated Tree trees = 1;
         |  Node chain = 2;
         |  Expr expr = 3;
         |}
         |
         |message Tree {
         |  int32 value = 1;
         |  repeated Tree children = 2;
         |}
         |
         |message Node {
         |  optional Node next = 1;
         |}
         |
         |message Expr {
         |  oneof value {
         |    Lit lit = 1;
         |    Add add = 2;
         |  }
         |}
         |
         |message Lit {
         |  int32 value = 1;
         |}
         |
         |message Add {
         |  Expr left = 1;
         |  Expr right = 2;
         |}
         |""".stripMargin
    ),
    golden[Generics.Boxes](
      "generic types named by their type arguments",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Boxes {
         |  BoxInt a = 1;
         |  BoxString b = 2;
         |  BoxListInt c = 3;
         |  PairStringBoxInt d = 4;
         |}
         |
         |message BoxInt {
         |  int32 value = 1;
         |}
         |
         |message BoxString {
         |  string value = 1;
         |}
         |
         |message BoxListInt {
         |  repeated int32 value = 1;
         |}
         |
         |message PairStringBoxInt {
         |  string first = 1;
         |  BoxInt second = 2;
         |}
         |""".stripMargin
    )
  )

  val rootWrappers: List[Golden] = List(
    golden[Int](
      "the root wrapper of Int",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message IntValue {
         |  int32 value = 1;
         |}
         |""".stripMargin
    ),
    golden[String](
      "the root wrapper of String",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message StringValue {
         |  string value = 1;
         |}
         |""".stripMargin
    ),
    golden[Char](
      "the root wrapper of Char",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message CharValue {
         |  uint32 value = 1;
         |}
         |""".stripMargin
    ),
    golden[UUID](
      "the root wrapper of UUID",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message UUIDValue {
         |  string value = 1;
         |}
         |""".stripMargin
    ),
    golden[Chunk[Byte]](
      "the root wrapper of Chunk[Byte]",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message ChunkByteValue {
         |  bytes value = 1;
         |}
         |""".stripMargin
    ),
    golden[Instant](
      "the root wrapper of Instant",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/timestamp.proto";
         |
         |message InstantValue {
         |  .google.protobuf.Timestamp value = 1;
         |}
         |""".stripMargin
    ),
    golden[Duration](
      "the root wrapper of Duration",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/duration.proto";
         |
         |message DurationValue {
         |  .google.protobuf.Duration value = 1;
         |}
         |""".stripMargin
    ),
    golden[Unit](
      "the root wrapper of Unit",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/empty.proto";
         |
         |message UnitValue {
         |  .google.protobuf.Empty value = 1;
         |}
         |""".stripMargin
    ),
    golden[Roots.Level](
      "the root wrapper of an enum",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message LevelValue {
         |  Level value = 1;
         |}
         |
         |enum Level {
         |  LEVEL_LOW = 0;
         |  LEVEL_HIGH = 1;
         |}
         |""".stripMargin
    ),
    golden[Option[Int]](
      "the root wrapper of Option[Int]",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message OptionIntValue {
         |  optional int32 value = 1;
         |}
         |""".stripMargin
    ),
    golden[Option[Roots.Point]](
      "the root wrapper of an Option of a record",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message OptionPointValue {
         |  optional Point value = 1;
         |}
         |
         |message Point {
         |  int32 x = 1;
         |  int32 y = 2;
         |}
         |""".stripMargin
    ),
    golden[List[Int]](
      "the root wrapper of List[Int]",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message ListIntValue {
         |  repeated int32 value = 1;
         |}
         |""".stripMargin
    ),
    golden[List[Roots.Point]](
      "the root wrapper of a List of records",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message ListPointValue {
         |  repeated Point value = 1;
         |}
         |
         |message Point {
         |  int32 x = 1;
         |  int32 y = 2;
         |}
         |""".stripMargin
    ),
    golden[Map[String, Int]](
      "the root wrapper of Map[String, Int]",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message MapStringIntValue {
         |  map<string, int32> value = 1;
         |}
         |""".stripMargin
    ),
    golden[Map[Double, String]](
      "the root wrapper of Map[Double, String]",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message MapDoubleStringValue {
         |  repeated MapDoubleStringEntry value = 1;
         |}
         |
         |message MapDoubleStringEntry {
         |  double key = 1;
         |  string value = 2;
         |}
         |""".stripMargin
    ),
    golden[Map[String, List[Int]]](
      "the root wrapper of Map[String, List[Int]]",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message MapStringListIntValue {
         |  map<string, ListIntValue> value = 1;
         |}
         |
         |message ListIntValue {
         |  repeated int32 value = 1;
         |}
         |""".stripMargin
    ),
    golden[Roots.Age](
      "the root wrapper of a newtype",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message AgeValue {
         |  int32 value = 1;
         |}
         |""".stripMargin
    )
  )

  val deduplication: List[Golden] = List(
    Golden(
      "8.3: the sint32 override splits Customer and Address",
      DedupOverride.codec,
      "shop.v1",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Order {
         |  Customer customer = 1;
         |  Customer2 referrer = 2;
         |}
         |
         |message Customer {
         |  Address billing = 1;
         |}
         |
         |message Address {
         |  sint32 zip = 1;
         |}
         |
         |message Customer2 {
         |  Address2 billing = 1;
         |}
         |
         |message Address2 {
         |  int32 zip = 1;
         |}
         |""".stripMargin
    ),
    golden[DedupPlain.Order](
      "8.3: without the override there is one Customer and one Address",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Order {
         |  Customer customer = 1;
         |  Customer referrer = 2;
         |}
         |
         |message Customer {
         |  Address billing = 1;
         |}
         |
         |message Address {
         |  int32 zip = 1;
         |}
         |""".stripMargin
    ),
    golden[Option[SharedWrapper.Node]](
      "8.3: the root wrapper and a value wrapper share OptionNodeValue",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message OptionNodeValue {
         |  optional Node value = 1;
         |}
         |
         |message Node {
         |  repeated OptionNodeValue next = 1;
         |}
         |""".stripMargin
    ),
    golden[Rederived.Twice](
      "8.3: a recursive variant derived twice is one message",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Twice {
         |  Expr first = 1;
         |  Expr second = 2;
         |}
         |
         |message Expr {
         |  oneof value {
         |    Lit lit = 1;
         |    Add add = 2;
         |  }
         |}
         |
         |message Lit {
         |  int32 value = 1;
         |}
         |
         |message Add {
         |  Expr left = 1;
         |  Expr right = 2;
         |}
         |""".stripMargin
    )
  )

  val imports: List[Golden] = List(
    golden[NoImports.Plain](
      "no import",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Plain {
         |  int32 id = 1;
         |  string name = 2;
         |}
         |""".stripMargin
    ),
    golden[TimestampImport.Stamped](
      "one import: Timestamp in every position",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/timestamp.proto";
         |
         |message Stamped {
         |  .google.protobuf.Timestamp at = 1;
         |  optional .google.protobuf.Timestamp maybe = 2;
         |  repeated .google.protobuf.Timestamp all = 3;
         |  map<string, .google.protobuf.Timestamp> by_name = 4;
         |}
         |""".stripMargin
    ),
    golden[DurationImport.Timed](
      "one import: Duration as a field and as an entry key",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/duration.proto";
         |
         |message Timed {
         |  .google.protobuf.Duration took = 1;
         |  repeated MapDurationIntEntry laps = 2;
         |}
         |
         |message MapDurationIntEntry {
         |  .google.protobuf.Duration key = 1;
         |  int32 value = 2;
         |}
         |""".stripMargin
    ),
    golden[EmptyImport.Signal](
      "one import: Empty",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/empty.proto";
         |
         |message Signal {
         |  .google.protobuf.Empty ping = 1;
         |}
         |""".stripMargin
    ),
    golden[AllImports.Event](
      "all three imports, sorted",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/duration.proto";
         |import "google/protobuf/empty.proto";
         |import "google/protobuf/timestamp.proto";
         |
         |message Event {
         |  .google.protobuf.Timestamp at = 1;
         |  .google.protobuf.Duration took = 2;
         |  .google.protobuf.Empty done = 3;
         |}
         |""".stripMargin
    )
  )

  val naming: List[Golden] = List(
    golden[Keywords.Reserved](
      "keyword-like names stay as they are",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Reserved {
         |  int32 map = 1;
         |  Optional optional = 2;
         |  string message = 3;
         |  bool option = 4;
         |  int64 oneof = 5;
         |  double syntax = 6;
         |  float repeated = 7;
         |  int32 reserved = 8;
         |  int32 package = 9;
         |  int32 import = 10;
         |  int32 enum = 11;
         |  int32 to = 12;
         |  int32 max = 13;
         |  bool true = 14;
         |  double inf = 15;
         |}
         |
         |message Optional {
         |  int32 value = 1;
         |}
         |""".stripMargin
    ),
    golden[ExactClash.Clash](
      "fooBar and foo_bar collide after SnakeCase",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Clash {
         |  int32 foo_bar = 1;
         |  int32 foo_bar_2 = 2;
         |  int32 foo_bar2_2 = 3;
         |}
         |""".stripMargin
    ),
    golden[JsonClash.Names](
      "fooBar and foo_Bar, and `a 1` and a1, collide by JSON name",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Names {
         |  int32 foo_bar = 1;
         |  int32 foo__bar_2 = 2;
         |  int32 a_1 = 3;
         |  int32 a1_2 = 4;
         |}
         |""".stripMargin
    ),
    golden[CaseNamedValue.Reading](
      "a case named Value is not named like the oneof",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Reading {
         |  oneof value {
         |    Value value_2 = 1;
         |    Missing missing = 2;
         |  }
         |}
         |
         |message Value {
         |  int32 amount = 1;
         |}
         |
         |message Missing {}
         |""".stripMargin
    ),
    golden[UnderscoreCases.Kind](
      "enum cases MyField and My_Field",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message KindValue {
         |  Kind value = 1;
         |}
         |
         |enum Kind {
         |  KIND_MY_FIELD = 0;
         |  KIND_MY__FIELD_2 = 1;
         |}
         |""".stripMargin
    ),
    golden[EnumPrefixes.Palette](
      "two enums whose values would clash without the prefix",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Palette {
         |  Light light = 1;
         |  Paint paint = 2;
         |}
         |
         |enum Light {
         |  LIGHT_RED = 0;
         |  LIGHT_GREEN = 1;
         |}
         |
         |enum Paint {
         |  PAINT_RED = 0;
         |  PAINT_BLUE = 1;
         |}
         |""".stripMargin
    ),
    golden[FlattenedLeaves.Color](
      "flattened leaves with equal names",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message ColorValue {
         |  Color value = 1;
         |}
         |
         |enum Color {
         |  COLOR_RED = 0;
         |  COLOR_ORANGE = 1;
         |  COLOR_RED_2 = 2;
         |  COLOR_BLUE = 3;
         |}
         |""".stripMargin
    ),
    golden[PascalSuffix.Color](
      "a suffix whose PascalCase key is taken: COLOR_RED_3",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message ColorValue {
         |  Color value = 1;
         |}
         |
         |enum Color {
         |  COLOR_RED = 0;
         |  COLOR_RED2 = 1;
         |  COLOR_RED_3 = 2;
         |}
         |""".stripMargin
    ),
    golden[FieldSuffix.Field](
      "a suffix whose PascalCase key is taken: FIELD_MY__FIELD_3",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message FieldValue {
         |  Field value = 1;
         |}
         |
         |enum Field {
         |  FIELD_MY_FIELD2 = 0;
         |  FIELD_MY_FIELD = 1;
         |  FIELD_MY__FIELD_3 = 2;
         |}
         |""".stripMargin
    ),
    golden[LeadingUnderscore.Color](
      "parts that differ only in leading underscores: COLOR_FOO_2",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message ColorValue {
         |  Color value = 1;
         |}
         |
         |enum Color {
         |  COLOR___FOO = 0;
         |  COLOR_FOO_2 = 1;
         |}
         |""".stripMargin
    ),
    golden[NonAsciiCase.Pastry](
      "a non-ASCII first letter: PASTRY_CLAIR_2",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message PastryValue {
         |  Pastry value = 1;
         |}
         |
         |enum Pastry {
         |  PASTRY__CLAIR = 0;
         |  PASTRY_CLAIR_2 = 1;
         |}
         |""".stripMargin
    ),
    golden[NegativeNumbers.Op](
      "the fallback names of values with negative numbers",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message OpValue {
         |  Op value = 1;
         |}
         |
         |enum Op {
         |  OP_MINUS = 0;
         |  OP_FIELD_NEG_1 = -1;
         |  OP_FIELD_NEG_2147483648 = -2147483648;
         |}
         |""".stripMargin
    ),
    golden[EnumNumbers.Gauge](
      "the enum value numbered 0 comes first",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Gauge {
         |  Level level = 1;
         |  repeated Level levels = 2;
         |}
         |
         |enum Level {
         |  LEVEL_UNKNOWN = 0;
         |  LEVEL_LOW = 1;
         |  LEVEL_HIGH = 7;
         |}
         |""".stripMargin
    ),
    golden[SharedTable.Paint](
      "messages and enum values share one table",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Paint {
         |  COLOR_RED red = 1;
         |  Color color = 2;
         |}
         |
         |message COLOR_RED {
         |  int32 x = 1;
         |}
         |
         |enum Color {
         |  COLOR_RED_2 = 0;
         |  COLOR_GREEN = 1;
         |}
         |""".stripMargin
    ),
    golden[EnumRenamed.Plans](
      "a renamed enum takes the prefix of its final name: TIER2_FREE",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Plans {
         |  Tier old = 1;
         |  Tier2 current = 2;
         |}
         |
         |enum Tier {
         |  TIER_FREE = 0;
         |  TIER_PRO = 1;
         |}
         |
         |enum Tier2 {
         |  TIER2_FREE = 0;
         |  TIER2_GOLD = 1;
         |}
         |""".stripMargin
    ),
    golden[FamilyNames.Holder](
      "a user type named DynamicRecord renames the family's message",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |import "google/protobuf/duration.proto";
         |import "google/protobuf/empty.proto";
         |import "google/protobuf/timestamp.proto";
         |
         |message Holder {
         |  DynamicRecord rec = 1;
         |  DynamicValue dv = 2;
         |}
         |
         |message DynamicRecord {
         |  int32 x = 1;
         |}
         |
         |message DynamicValue {
         |  oneof value {
         |    .google.protobuf.Empty unit_value = 1;
         |    bool boolean_value = 2;
         |    int32 byte_value = 3;
         |    int32 short_value = 4;
         |    int32 int_value = 5;
         |    int64 long_value = 6;
         |    float float_value = 7;
         |    double double_value = 8;
         |    uint32 char_value = 9;
         |    string string_value = 10;
         |    string big_int_value = 11;
         |    string big_decimal_value = 12;
         |    int32 day_of_week_value = 13;
         |    .google.protobuf.Duration duration_value = 14;
         |    .google.protobuf.Timestamp instant_value = 15;
         |    string local_date_value = 16;
         |    string local_date_time_value = 17;
         |    string local_time_value = 18;
         |    int32 month_value = 19;
         |    string month_day_value = 20;
         |    string offset_date_time_value = 21;
         |    string offset_time_value = 22;
         |    string period_value = 23;
         |    int32 year_value = 24;
         |    string year_month_value = 25;
         |    string zone_id_value = 26;
         |    int32 zone_offset_value = 27;
         |    string zoned_date_time_value = 28;
         |    string currency_value = 29;
         |    string uuid_value = 30;
         |    DynamicRecord2 record_value = 31;
         |    DynamicVariant variant_value = 32;
         |    DynamicSequence sequence_value = 33;
         |    DynamicMap map_value = 34;
         |    .google.protobuf.Empty null_value = 35;
         |  }
         |}
         |
         |message DynamicRecord2 {
         |  repeated DynamicField fields = 1;
         |}
         |
         |message DynamicField {
         |  string name = 1;
         |  DynamicValue value = 2;
         |}
         |
         |message DynamicVariant {
         |  string case_name = 1;
         |  DynamicValue value = 2;
         |}
         |
         |message DynamicSequence {
         |  repeated DynamicValue elements = 1;
         |}
         |
         |message DynamicMap {
         |  repeated DynamicEntry entries = 1;
         |}
         |
         |message DynamicEntry {
         |  DynamicValue key = 1;
         |  DynamicValue value = 2;
         |}
         |""".stripMargin
    ),
    golden[GeneratedNames.Holder](
      "types named like generated messages: IntValue and OptionIntValue",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Holder {
         |  IntValue a = 1;
         |  repeated OptionIntValue b = 2;
         |  OptionIntValue2 c = 3;
         |}
         |
         |message IntValue {
         |  int32 value = 1;
         |}
         |
         |message OptionIntValue {
         |  optional int32 value = 1;
         |}
         |
         |message OptionIntValue2 {
         |  optional int32 value = 1;
         |}
         |""".stripMargin
    ),
    golden[Backticks.Odd](
      "backticked names with spaces, symbols, non-ASCII letters and leading digits",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Odd {
         |  string first_name = 1;
         |  string e_mail = 2;
         |  int32 a_b = 3;
         |  int32 _n_code = 4;
         |  bool _2fa = 5;
         |  int32 field_6 = 6;
         |  int32 gr__e = 7;
         |  WeirdType weird = 8;
         |  T3D solid = 9;
         |  BerTyp _ber = 10;
         |}
         |
         |message WeirdType {
         |  int32 x = 1;
         |}
         |
         |message T3D {
         |  int32 x = 1;
         |}
         |
         |message BerTyp {
         |  int32 x = 1;
         |}
         |""".stripMargin
    )
  )

  val mapEntries: List[Golden] = List(
    golden[CacheMap.Cache](
      "map rule: cache_2, whose entry type would hide CacheEntry",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Cache {
         |  map<string, CacheEntry> cache_2 = 1;
         |}
         |
         |message CacheEntry {
         |  int32 hits = 1;
         |}
         |""".stripMargin
    ),
    golden[StatsRecord.Stats](
      "map rule: log_2 next to a message LogEntry",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Stats {
         |  map<string, int32> log_2 = 1;
         |  LogEntry last = 2;
         |}
         |
         |message LogEntry {
         |  string line = 1;
         |}
         |""".stripMargin
    ),
    golden[StatsEnum.Stats](
      "map rule: log_2 next to an enum LogEntry",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Stats {
         |  map<string, int32> log_2 = 1;
         |  LogEntry last = 2;
         |}
         |
         |enum LogEntry {
         |  LOG_ENTRY_INFO = 0;
         |  LOG_ENTRY_WARN = 1;
         |}
         |""".stripMargin
    ),
    golden[PairMaps.Pair](
      "map rule: foo_2, whose entry type would hide the value type of bar",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Pair {
         |  map<string, int32> foo_2 = 1;
         |  map<string, FooEntry> bar = 2;
         |}
         |
         |message FooEntry {
         |  int32 x = 1;
         |}
         |""".stripMargin
    ),
    golden[TwinMaps.Twin](
      "map rule: _foo_2, whose entry type would be FooEntry twice",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Twin {
         |  map<string, int32> foo = 1;
         |  map<string, int32> _foo_2 = 2;
         |}
         |""".stripMargin
    ),
    golden[MixedMaps.Mixed](
      "map rule: map_double_string_2 next to the declared entry MapDoubleStringEntry",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Mixed {
         |  repeated MapDoubleStringEntry by_double = 1;
         |  map<string, int32> map_double_string_2 = 2;
         |}
         |
         |message MapDoubleStringEntry {
         |  double key = 1;
         |  string value = 2;
         |}
         |""".stripMargin
    ),
    golden[WrapperMap.Holder](
      "map rule: value_2 in a value wrapper",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Holder {
         |  repeated MapStringValueEntryValue maps = 1;
         |}
         |
         |message MapStringValueEntryValue {
         |  map<string, ValueEntry> value_2 = 1;
         |}
         |
         |message ValueEntry {
         |  int32 v = 1;
         |}
         |""".stripMargin
    ),
    golden[SelfEntry.FooEntry](
      "map rule: foo_2 in a FooEntry that refers to itself",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message FooEntry {
         |  map<string, int32> foo_2 = 1;
         |  optional FooEntry next = 2;
         |}
         |""".stripMargin
    ),
    golden[PlainEntry.FooEntry](
      "map rule: foo in a FooEntry that does not refer to itself",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message FooEntry {
         |  map<string, int32> foo = 1;
         |}
         |""".stripMargin
    ),
    golden[OtherScope.Root](
      "map rule: scores in A, which does not refer to ScoresEntry",
      """|syntax = "proto3";
         |
         |package shop.v1;
         |
         |message Root {
         |  A a = 1;
         |  ScoresEntry b = 2;
         |}
         |
         |message A {
         |  map<string, int32> scores = 1;
         |}
         |
         |message ScoresEntry {
         |  int32 n = 1;
         |}
         |""".stripMargin
    )
  )

  val packages: List[Golden] = List(
    golden[GooglePackage.Shipment](
      "package com.google.shop, with a field named google",
      """|syntax = "proto3";
         |
         |package com.google.shop;
         |
         |import "google/protobuf/timestamp.proto";
         |
         |message Shipment {
         |  string google = 1;
         |  .google.protobuf.Timestamp at = 2;
         |}
         |""".stripMargin,
      "com.google.shop"
    ),
    golden[GooglePackage.Shipment](
      "package google",
      """|syntax = "proto3";
         |
         |package google;
         |
         |import "google/protobuf/timestamp.proto";
         |
         |message Shipment {
         |  string google = 1;
         |  .google.protobuf.Timestamp at = 2;
         |}
         |""".stripMargin,
      "google"
    ),
    golden[GooglePackage.Shipment](
      "package google.protobufs, which only starts with the letters of google.protobuf",
      """|syntax = "proto3";
         |
         |package google.protobufs;
         |
         |import "google/protobuf/timestamp.proto";
         |
         |message Shipment {
         |  string google = 1;
         |  .google.protobuf.Timestamp at = 2;
         |}
         |""".stripMargin,
      "google.protobufs"
    ),
    golden[KeywordPackage.Ping](
      "package _v1.Shop_2, with segments that start with _ and hold capitals and digits",
      """|syntax = "proto3";
         |
         |package _v1.Shop_2;
         |
         |message Ping {
         |  int32 id = 1;
         |}
         |""".stripMargin,
      "_v1.Shop_2"
    ),
    golden[KeywordPackage.Ping](
      "package message.syntax.option.v1",
      """|syntax = "proto3";
         |
         |package message.syntax.option.v1;
         |
         |message Ping {
         |  int32 id = 1;
         |}
         |""".stripMargin,
      "message.syntax.option.v1"
    ),
    golden[EmptyPackage.Timestamp](
      "the empty package, with a message named Timestamp",
      """|syntax = "proto3";
         |
         |import "google/protobuf/timestamp.proto";
         |
         |message Timestamp {
         |  .google.protobuf.Timestamp at = 1;
         |  string label = 2;
         |}
         |""".stripMargin,
      ""
    )
  )

  /** Every entry. */
  val all: List[Golden] = shapes ++ rootWrappers ++ deduplication ++ imports ++ naming ++ mapEntries ++ packages
}
