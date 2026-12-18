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

import zio.blocks.schema._
import zio.blocks.schema.protobuf.GoldenVectors.DynamicFields
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.schema.protobuf.internal._
import zio.blocks.typeid.TypeId
import zio.test._
import java.time.{DayOfWeek, Instant}

object ProtobufDynamicValueSpec extends SchemaBaseSpec {
  case class Holder(dv: DynamicValue)
  object Holder {
    implicit val schema: Schema[Holder] = Schema.derived
  }

  case class Defaulted(dv: DynamicValue = DynamicValue.Primitive(PrimitiveValue.Int(7)))
  object Defaulted {
    implicit val schema: Schema[Defaulted] = Schema.derived
  }

  case class Address(street: String, city: String)
  object Address {
    implicit val schema: Schema[Address] = Schema.derived
  }

  case class Customer(id: Long, name: String, address: Option[Address], tags: List[String])
  object Customer {
    implicit val schema: Schema[Customer] = Schema.derived
  }

  case class Line(sku: String, qty: Int)
  object Line {
    implicit val schema: Schema[Line] = Schema.derived
  }

  case class Order(customer: Customer, lines: List[Line])
  object Order {
    implicit val schema: Schema[Order] = Schema.derived
  }

  case class Node(next: Option[Node])
  object Node {
    implicit val schema: Schema[Node] = Schema.derived
  }

  private[this] val codec = codecOf[DynamicValue]

  private[this] def int(value: Int): DynamicValue = DynamicValue.Primitive(PrimitiveValue.Int(value))

  private[this] def string(value: String): DynamicValue = DynamicValue.Primitive(PrimitiveValue.String(value))

  /**
   * The nesting level of the deepest message in the encoding of `dv`, a
   * `DynamicValue` message at `level`, by the table of 4.10: a record field or
   * a map key or value is 3 levels below (`DynamicRecord` or `DynamicMap`,
   * `DynamicField` or `DynamicEntry`, `DynamicValue`), a sequence element or a
   * variant's value 2, and the well-known-type message of `Unit`, `Null`, an
   * `Instant` or a `Duration` 1. An empty record, sequence or map is its own
   * message, 1 level below.
   */
  private[this] def deepest(dv: DynamicValue, level: Int): Int = dv match {
    case DynamicValue.Primitive(value) =>
      value match {
        case PrimitiveValue.Unit | _: PrimitiveValue.Instant | _: PrimitiveValue.Duration => level + 1
        case _                                                                            => level
      }
    case DynamicValue.Record(fields) =>
      if (fields.isEmpty) level + 1 else fields.map(field => deepest(field._2, level + 3)).max
    case DynamicValue.Variant(_, value)  => deepest(value, level + 2)
    case DynamicValue.Sequence(elements) =>
      if (elements.isEmpty) level + 1 else elements.map(deepest(_, level + 2)).max
    case DynamicValue.Map(entries) =>
      if (entries.isEmpty) level + 1
      else entries.map(entry => Math.max(deepest(entry._1, level + 3), deepest(entry._2, level + 3))).max
    case DynamicValue.Null => level + 1
  }

  /**
   * The levels that the encoding of `schema` with `Schema[DynamicSchema]`
   * needs: the root `DynamicSchema` record is level 0, and its `reflect` field
   * holds the `DynamicValue` of `DynamicSchema.toDynamicValue` at level 1.
   */
  private[this] def levels(schema: DynamicSchema): Int = deepest(DynamicSchema.toDynamicValue(schema), 1)

  /** `value` inside `depth` nested records, each with the one field `f`. */
  private[this] def inRecords(depth: Int, value: DynamicValue): DynamicValue =
    (1 to depth).foldLeft(value)((inner, _) => DynamicValue.Record("f" -> inner))

  /** `Node` with `depth` nested `Some`s. */
  private[this] def nested(depth: Int): Node = (1 to depth).foldLeft(Node(None))((node, _) => Node(Some(node)))

  private[this] def messageOf(tpe: ProtoType): MessageDef = tpe match {
    case ProtoType.MessageRef(definition) => definition
    case other                            => throw new AssertionError(s"not a message: $other")
  }

  /**
   * The codecs of the slots of `message`, a message codec with a slot table.
   */
  private[this] def slotCodecs(message: ProtobufCodec[?]): List[ProtobufCodec[Any]] =
    message.asInstanceOf[SlotMessageCodec[?]].table.slots.toList.map(_.codec)

  /** `field` as a line of a `.proto` message, without the indentation. */
  private[this] def line(field: FieldDef): String = {
    val tpe = field.tpe match {
      case ProtoType.Scalar(name)           => name
      case ProtoType.WellKnown(fullName, _) => "." + fullName
      case ProtoType.MessageRef(definition) => definition.baseName
      case ProtoType.EnumRef(definition)    => definition.baseName
    }
    (if (field.label == FieldLabel.Repeated) "repeated " else "") + s"$tpe ${field.name} = ${field.number};"
  }

  /**
   * The message definitions reachable from `root`, in the order of a
   * depth-first walk over their fields.
   */
  private[this] def reachable(root: MessageDef): List[MessageDef] = {
    val visited                             = new java.util.IdentityHashMap[MessageDef, Unit]
    val order                               = List.newBuilder[MessageDef]
    def visit(definition: MessageDef): Unit =
      if (!visited.containsKey(definition)) {
        visited.put(definition, ())
        order += definition
        (definition.fields ++ definition.oneofMembers).foreach { field =>
          field.tpe match {
            case ProtoType.MessageRef(target) => visit(target)
            case _                            => ()
          }
        }
      }
    visit(root)
    order.result()
  }

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufDynamicValueSpec")(
    suite("descriptors")(
      test("the family is the seven messages of 4.10, in the order of a depth-first walk") {
        val definitions = reachable(messageOf(codec.descriptor))
        val members     = List(
          ".google.protobuf.Empty unit_value = 1;",
          "bool boolean_value = 2;",
          "int32 byte_value = 3;",
          "int32 short_value = 4;",
          "int32 int_value = 5;",
          "int64 long_value = 6;",
          "float float_value = 7;",
          "double double_value = 8;",
          "uint32 char_value = 9;",
          "string string_value = 10;",
          "string big_int_value = 11;",
          "string big_decimal_value = 12;",
          "int32 day_of_week_value = 13;",
          ".google.protobuf.Duration duration_value = 14;",
          ".google.protobuf.Timestamp instant_value = 15;",
          "string local_date_value = 16;",
          "string local_date_time_value = 17;",
          "string local_time_value = 18;",
          "int32 month_value = 19;",
          "string month_day_value = 20;",
          "string offset_date_time_value = 21;",
          "string offset_time_value = 22;",
          "string period_value = 23;",
          "int32 year_value = 24;",
          "string year_month_value = 25;",
          "string zone_id_value = 26;",
          "int32 zone_offset_value = 27;",
          "string zoned_date_time_value = 28;",
          "string currency_value = 29;",
          "string uuid_value = 30;",
          "DynamicRecord record_value = 31;",
          "DynamicVariant variant_value = 32;",
          "DynamicSequence sequence_value = 33;",
          "DynamicMap map_value = 34;",
          ".google.protobuf.Empty null_value = 35;"
        )
        assertTrue(
          definitions.map(_.baseName) == List(
            "DynamicValue",
            "DynamicRecord",
            "DynamicField",
            "DynamicVariant",
            "DynamicSequence",
            "DynamicMap",
            "DynamicEntry"
          ),
          definitions.map(_.kind) == MessageKind.Oneof :: List.fill(6)(MessageKind.Record),
          definitions.head.fields.isEmpty,
          definitions.head.oneofMembers.toList.map(line) == members,
          definitions.tail.map(_.fields.toList.map(line)) == List(
            List("repeated DynamicField fields = 1;"),
            List("string name = 1;", "DynamicValue value = 2;"),
            List("string case_name = 1;", "DynamicValue value = 2;"),
            List("repeated DynamicValue elements = 1;"),
            List("repeated DynamicEntry entries = 1;"),
            List("DynamicValue key = 1;", "DynamicValue value = 2;")
          ),
          definitions.tail.forall(_.oneofMembers.isEmpty),
          definitions.map(_.key).distinct.length == 7,
          definitions.forall(_.key.role == DefRole.Type),
          definitions.head.key.typeId == TypeId.of[DynamicValue],
          definitions.head eq DynamicValueCodec.valueDef
        )
      },
      test("the codecs carry the definitions: a root message whose repeated fields hold family messages") {
        val record   = slotCodecs(codec)(30)
        val repeated = List(record, slotCodecs(codec)(32), slotCodecs(codec)(33)).map(slotCodecs(_).head)
        assertTrue(
          codec.kind == CodecKind.Message,
          codec.isRootMessage,
          codec.typeId == TypeId.of[DynamicValue],
          codec.absentRule == Absent.Missing,
          record.descriptor == ProtoType.MessageRef(DynamicValueCodec.recordDef),
          repeated.map(_.kind) == List.fill(3)(CodecKind.Repeated),
          repeated.map(_.fieldLabel) == List.fill(3)(FieldLabel.Repeated),
          repeated.map(_.typeId) == List(
            DynamicValueCodec.fieldDef.key.typeId,
            TypeId.of[DynamicValue],
            DynamicValueCodec.entryDef.key.typeId
          )
        )
      }
    ),
    suite("cases")(
      test("the golden vectors cover every member of the oneof") {
        def member(dv: DynamicValue): Int = dv match {
          case DynamicValue.Primitive(value) => value.typeIndex + 1
          case other                         => other.typeIndex + 30
        }
        val members = GoldenVectors.dynamicValues.map(_.value).collect { case dv: DynamicValue => member(dv) }.toSet
        assertTrue(members == (1 to 35).toSet)
      },
      test("Schema[DynamicValue] derives the family's codec, which is a root message") {
        val derived = Schema[DynamicValue].derive(ProtobufFormat)
        assertTrue(
          derived eq Schema[DynamicValue].derive(ProtobufFormat),
          toHex(derived.encode(int(0))) == "28 00",
          derived.decode(fromHex("28 00")) == Right(int(0))
        )
      },
      test("a schema built on Schema[DynamicValue], such as the schema of TypeId, round trips") {
        val typeIdCodec = DynamicSchema.typeIdSchema.derive(ProtobufFormat)
        roundTrip(TypeId.of[Map[String, List[Int]]]: TypeId[?], typeIdCodec) &&
        roundTrip(TypeId.of[Order]: TypeId[?], typeIdCodec)
      }
    ),
    suite("properties")(
      test("DynamicValueGen values round trip at the root") {
        check(DynamicValueGen.genDynamicValue)(dv => roundTrip(dv, codec))
      },
      test("DynamicValueGen values round trip in a record field") {
        check(DynamicValueGen.genDynamicValue)(dv => roundTrip(Holder(dv)))
      }
    ),
    suite("decoding")(
      test("two occurrences of the record member merge, with the fields in order") {
        decodes(
          "fa 01 09 0a 07 0a 01 61 12 02 28 01 fa 01 09 0a 07 0a 01 62 12 02 28 02",
          DynamicValue.Record("a" -> int(1), "b" -> int(2)),
          codec
        )
      },
      test("a later occurrence of a member replaces the value, and of another member the case") {
        decodes("28 01 28 02", int(2), codec) &&
        decodes("28 01 52 01 61", string("a"), codec) &&
        decodes("52 01 61 28 05", int(5), codec) &&
        decodes("fa 01 09 0a 07 0a 01 61 12 02 28 01 28 05", int(5), codec) &&
        decodes("fa 01 09 0a 07 0a 01 61 12 02 28 01 28 05 fa 01 00", DynamicValue.Record.empty, codec)
      },
      test("a superseded record member is not decoded") {
        decodes("fa 01 02 0a 05 28 05", int(5), codec) &&
        decodeError("28 05 fa 01 02 0a 05", "Length 5 exceeds the 0 remaining bytes", ".", codec)
      },
      test("occurrences of a DynamicValue field merge as messages do") {
        decodes("0a 02 28 01 0a 02 28 02", Holder(int(2))) &&
        decodes(
          "0a 02 28 00 12 02 28 01 12 02 52 00",
          DynamicFields(int(0), Some(string("")), Nil, Map.empty, Map.empty)
        )
      },
      test("unknown fields and members with an unexpected wire type are skipped") {
        decodes("a0 02 01 28 05", int(5), codec) &&
        decodes("2a 01 61 28 05", int(5), codec) &&
        decodes("fa 01 0b 0a 09 18 07 0a 01 61 12 02 28 01", DynamicValue.Record("a" -> int(1)), codec)
      },
      test("an absent DynamicValue fails with Missing field number N") {
        decodeError[Holder]("", "Missing field number 1", ".") &&
        decodeError("fa 01 05 0a 03 0a 01 61", "Missing field number 2", ".", codec) &&
        decodeError("82 02 03 0a 01 63", "Missing field number 2", ".", codec) &&
        decodeError("92 02 06 0a 04 12 02 28 01", "Missing field number 1", ".", codec) &&
        decodeError("92 02 06 0a 04 0a 02 28 01", "Missing field number 2", ".", codec) &&
        decodeError[Holder]("0a 07 fa 01 04 0a 02 0a 00", "Missing field number 2", ".dv")
      },
      test("an absent DynamicValue key or value of a map fails with Missing field number N") {
        decodeError[DynamicFields]("0a 02 28 00 22 03 0a 01 6b", "Missing field number 2", ".byName.at(0)") &&
        decodeError[DynamicFields]("0a 02 28 00 2a 02 10 03", "Missing field number 1", ".byValue.at(0)")
      },
      test("an absent DynamicValue field with a Scala default decodes to the default") {
        decodes("", Defaulted(int(7))) && roundTrip(Defaulted(int(0)), "0a 02 28 00")
      },
      test("an error inside a DynamicValue has the path of the field that holds it") {
        val byte = "Expected a value from -128 to 127, got 300"
        decodeError[Holder]("0a 0d fa 01 0a 0a 08 0a 01 61 12 03 18 ac 02", byte, ".dv") &&
        decodeError[Holder]("0a 0d fa 01 0a 0a 08 12 03 18 ac 02 0a 01 61", byte, ".dv") &&
        decodeError[Holder]("0a 0a 8a 02 07 0a 05 52 03 61 ff 62", "Invalid UTF-8 in string", ".dv") &&
        passedThroughError[Holder]("0a 0a 82 02 07 0a 01 63 12 02 68 00", ".dv")(DayOfWeek.of(0))
      }
    ),
    // The level counts below come from the schema module's representation of a DynamicSchema
    // (`DynamicSchema.toDynamicValue`), so they change when it does. Design 4.10 measured them with
    // zio-blocks-schema 0.0.58, whose DynamicSchema, TypeIdSchemas and DynamicValue are this branch's.
    suite("Schema[DynamicSchema]")(
      test("the DynamicSchema of Order, which needs 81 levels, round trips") {
        val schema      = Schema[Order].toDynamicSchema
        val schemaCodec = codecOf[DynamicSchema]
        val bytes       = schemaCodec.encode(schema)
        val decoded     = schemaCodec.decode(bytes)
        assertTrue(
          levels(schema) == 81,
          decoded == Right(schema),
          decoded.map(value => toHex(schemaCodec.encode(value))) == Right(toHex(bytes))
        )
      },
      test("the DynamicSchemas of 4.10 need the levels it lists, and those within 100 round trip") {
        val schemaCodec = codecOf[DynamicSchema]
        val fitting     = List(
          Schema[Int].toDynamicSchema,
          Schema[List[Int]].toDynamicSchema,
          Schema[Address].toDynamicSchema,
          Schema[Customer].toDynamicSchema
        )
        assertTrue(
          fitting.map(levels) == List(14, 22, 41, 71),
          levels(Schema[Option[Order]].toDynamicSchema) == 101,
          fitting.forall(schema => schemaCodec.decode(schemaCodec.encode(schema)) == Right(schema))
        )
      }
    ),
    suite("nesting limit")(
      test("33 nested records around an Instant reach level 100 and decode") {
        val value =
          inRecords(33, DynamicValue.Primitive(PrimitiveValue.Instant(Instant.ofEpochSecond(1700000000L, 5L))))
        assertTrue(deepest(value, 0) == 100) && roundTrip(value, codec)
      },
      test("33 nested records around a variant reach level 101, encode and fail to decode") {
        val value = inRecords(33, DynamicValue.Variant("c", int(1)))
        val bytes = codec.encode(value)
        assertTrue(deepest(value, 0) == 101, bytes.nonEmpty) &&
        decodeErrorBytes(bytes, "Message nesting exceeds 100 levels", ".", codec)
      },
      test("the DynamicSchema of Option[Order], which needs 101 levels, encodes and fails to decode") {
        val schemaCodec = codecOf[DynamicSchema]
        val bytes       = schemaCodec.encode(Schema[Option[Order]].toDynamicSchema)
        assertTrue(bytes.nonEmpty) &&
        decodeErrorBytes(bytes, "Message nesting exceeds 100 levels", ".reflect", schemaCodec)
      },
      test("Node with 100 nested Somes decodes, and with 101 fails at the full path") {
        roundTrip(nested(100)) &&
        decodeErrorBytes(
          codecOf[Node].encode(nested(101)),
          "Message nesting exceeds 100 levels",
          ".next.when[Some]" * 100 + ".next",
          codecOf[Node]
        )
      }
    )
  )
}
