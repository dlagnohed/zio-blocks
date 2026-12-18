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

package zio.blocks.schema.protobuf.internal

import zio.blocks.chunk.{Chunk, ChunkBuilder}
import zio.blocks.schema.{DynamicValue, PrimitiveValue}
import zio.blocks.schema.binding.{RegisterOffset, Registers}
import zio.blocks.schema.protobuf.ProtobufCodec
import zio.blocks.typeid.{Owner, TypeId}
import scala.annotation.switch

/**
 * The message family of `DynamicValue` (4.10). `DynamicValue` is a message with
 * one `oneof value`. Its members are `unit_value = 1` (a
 * `google.protobuf.Empty`), then one member for each other primitive type,
 * numbered `PrimitiveValue#typeIndex + 1` and written with the codecs of table
 * 4.2 (`Instant` as `google.protobuf.Timestamp`, `Duration` as
 * `google.protobuf.Duration`), then `record_value = 31`, `variant_value = 32`,
 * `sequence_value = 33`, `map_value = 34` and `null_value = 35` (a
 * `google.protobuf.Empty`). The other six messages are
 * `DynamicRecord { repeated DynamicField fields = 1; }`,
 * `DynamicField { string name = 1; DynamicValue value = 2; }`,
 * `DynamicVariant { string case_name = 1; DynamicValue value = 2; }`,
 * `DynamicSequence { repeated DynamicValue elements = 1; }`,
 * `DynamicMap { repeated DynamicEntry entries = 1; }` and
 * `DynamicEntry { DynamicValue key = 1; DynamicValue value = 2; }`.
 *
 * Every message of the family decodes with the shared loop of its slot table,
 * so merges, unknown fields, absent fields and the nesting limit behave as for
 * any other message, and `finish` builds the value: for `DynamicValue` a 35-way
 * switch over the member that was set last. `DynamicValue` is written by a
 * switch over the value, which writes the member of the value's case whatever
 * the value is, so `Primitive(Int(0))` is `28 00`. Record fields, sequence
 * elements and map entries keep their order and their duplicates. No slot of
 * the family adds a path segment, so an error inside a `DynamicValue` has the
 * path of the field that holds it: the name of a `DynamicField` may come after
 * its value.
 */
private[protobuf] object DynamicValueCodec {

  /**
   * The id of `DynamicValue`, the key of the family's root message and the name
   * in its "No case" error.
   */
  val typeId: TypeId[DynamicValue] = TypeId.of[DynamicValue]

  /**
   * The owner of the ids that key the six messages besides `DynamicValue`,
   * which no Scala type stands for.
   */
  private[this] val familyOwner: Owner = Owner.fromPackagePath("zio.blocks.schema.protobuf.internal")

  // The registers of a `DynamicValue` message. Only the register of the member that was set last is read (9.3), so
  // the members share one register per register type: the long and double members the 8 bytes at 0, the int and float
  // members the 4 bytes at 8, the short and char members the 2 bytes at 12, the boolean and byte members the byte at
  // 14, and every other member the object slot 0. `Unit` and `Null` have no register (type tag 9).
  private[this] val LongOffset: RegisterOffset.RegisterOffset     = RegisterOffset.Zero
  private[this] val IntOffset: RegisterOffset.RegisterOffset      = RegisterOffset(longs = 1)
  private[this] val ShortOffset: RegisterOffset.RegisterOffset    = RegisterOffset(longs = 1, ints = 1)
  private[this] val ByteOffset: RegisterOffset.RegisterOffset     = RegisterOffset(longs = 1, ints = 1, shorts = 1)
  private[this] val ObjectOffset: RegisterOffset.RegisterOffset   = RegisterOffset.Zero
  private[this] val ValueRegisters: RegisterOffset.RegisterOffset =
    RegisterOffset(longs = 1, ints = 1, shorts = 1, bytes = 1, objects = 1)

  /**
   * The object slot of the second field of a `DynamicField`, `DynamicVariant`
   * or `DynamicEntry`.
   */
  private[this] val SecondObject: RegisterOffset.RegisterOffset = RegisterOffset(objects = 1)

  /**
   * The names of the 35 members of the `oneof`, by case index: the member
   * number minus 1.
   */
  private[this] val memberNames: Array[String] = Array(
    "unit_value",
    "boolean_value",
    "byte_value",
    "short_value",
    "int_value",
    "long_value",
    "float_value",
    "double_value",
    "char_value",
    "string_value",
    "big_int_value",
    "big_decimal_value",
    "day_of_week_value",
    "duration_value",
    "instant_value",
    "local_date_value",
    "local_date_time_value",
    "local_time_value",
    "month_value",
    "month_day_value",
    "offset_date_time_value",
    "offset_time_value",
    "period_value",
    "year_value",
    "year_month_value",
    "zone_id_value",
    "zone_offset_value",
    "zoned_date_time_value",
    "currency_value",
    "uuid_value",
    "record_value",
    "variant_value",
    "sequence_value",
    "map_value",
    "null_value"
  )

  /**
   * The codecs of the 30 primitive members, by case index, which is
   * `PrimitiveValue#typeIndex`.
   */
  private[this] val primitiveCodecs: Array[ProtobufCodec[?]] = Array(
    WellKnownCodecs.empty,
    ScalarCodecs.boolean,
    ScalarCodecs.byte,
    ScalarCodecs.short,
    ScalarCodecs.int32,
    ScalarCodecs.int64,
    ScalarCodecs.float,
    ScalarCodecs.double,
    ScalarCodecs.char,
    ScalarCodecs.string,
    ScalarCodecs.bigInt,
    ScalarCodecs.bigDecimal,
    ScalarCodecs.dayOfWeek,
    WellKnownCodecs.duration,
    WellKnownCodecs.timestamp,
    ScalarCodecs.localDate,
    ScalarCodecs.localDateTime,
    ScalarCodecs.localTime,
    ScalarCodecs.month,
    ScalarCodecs.monthDay,
    ScalarCodecs.offsetDateTime,
    ScalarCodecs.offsetTime,
    ScalarCodecs.period,
    ScalarCodecs.year,
    ScalarCodecs.yearMonth,
    ScalarCodecs.zoneId,
    ScalarCodecs.zoneOffset,
    ScalarCodecs.zonedDateTime,
    ScalarCodecs.currency,
    ScalarCodecs.uuid
  )

  /**
   * The slot of the member with case index `index`: its number is `index + 1`,
   * it is written whatever its value, and it stores its value in the shared
   * register of its type tag.
   */
  private[this] def memberSlot(index: Int): FieldSlot = {
    val typeTag = (index: @switch) match {
      case 0  => 9
      case 1  => 5
      case 2  => 6
      case 3  => 8
      case 4  => 1
      case 5  => 2
      case 6  => 3
      case 7  => 4
      case 8  => 7
      case 34 => 9
      case _  => 0
    }
    val offset = (typeTag: @switch) match {
      case 1 | 3 => IntOffset
      case 2 | 4 => LongOffset
      case 5 | 6 => ByteOffset
      case 7 | 8 => ShortOffset
      case _     => ObjectOffset
    }
    new FieldSlot(index + 1, memberNames(index), null, index, offset, typeTag, true, FieldSlot.NoDefault)
  }

  /**
   * The slot of a field of the other six messages, which holds a reference in
   * the object slot `offset`.
   */
  private[this] def fieldSlot(number: Int, name: String, offset: RegisterOffset.RegisterOffset): FieldSlot =
    new FieldSlot(number, name, null, -1, offset, 0, false, FieldSlot.NoDefault)

  /**
   * The definition of one of the six messages besides `DynamicValue`: a plain
   * message named `name`.
   */
  private[this] def familyDef(name: String): MessageDef =
    new MessageDef(DefKey(TypeId.nominal[Any](name, familyOwner), DefRole.Type), MessageKind.Record, name)

  /**
   * `DynamicValue`, a `oneof` message keyed by the id of `DynamicValue`, whose
   * members are its `oneofMembers`.
   */
  val valueDef: MessageDef = new MessageDef(DefKey(typeId, DefRole.Type), MessageKind.Oneof, "DynamicValue")

  val recordDef: MessageDef   = familyDef("DynamicRecord")
  val fieldDef: MessageDef    = familyDef("DynamicField")
  val variantDef: MessageDef  = familyDef("DynamicVariant")
  val sequenceDef: MessageDef = familyDef("DynamicSequence")
  val mapDef: MessageDef      = familyDef("DynamicMap")
  val entryDef: MessageDef    = familyDef("DynamicEntry")

  private[this] val valueTable  = new SlotTable(Array.tabulate(memberNames.length)(memberSlot))
  private[this] val recordTable = new SlotTable(Array(fieldSlot(1, "fields", ObjectOffset)))
  private[this] val fieldTable  =
    new SlotTable(Array(fieldSlot(1, "name", ObjectOffset), fieldSlot(2, "value", SecondObject)))
  private[this] val variantTable =
    new SlotTable(Array(fieldSlot(1, "case_name", ObjectOffset), fieldSlot(2, "value", SecondObject)))
  private[this] val sequenceTable = new SlotTable(Array(fieldSlot(1, "elements", ObjectOffset)))
  private[this] val mapTable      = new SlotTable(Array(fieldSlot(1, "entries", ObjectOffset)))
  private[this] val entryTable    =
    new SlotTable(Array(fieldSlot(1, "key", ObjectOffset), fieldSlot(2, "value", SecondObject)))

  /**
   * The codec of `DynamicValue`, the root message of the family. Its
   * initializer creates the seven messages, which refer to each other, sets the
   * codecs of their slots, initializes their slot tables and fills their
   * definitions.
   */
  val codec: MessageCodec[DynamicValue] = {
    val valueMessage    = new ValueMessage(valueTable, valueDef)
    val recordMessage   = new RecordMessage(recordTable, recordDef)
    val fieldMessage    = new FieldMessage(fieldTable, fieldDef)
    val variantMessage  = new VariantMessage(variantTable, variantDef)
    val sequenceMessage = new SequenceMessage(sequenceTable, sequenceDef)
    val mapMessage      = new MapMessage(mapTable, mapDef)
    val entryMessage    = new EntryMessage(entryTable, entryDef)
    val members         = valueTable.slots
    var idx             = 0
    while (idx < primitiveCodecs.length) {
      members(idx).setCodec(primitiveCodecs(idx))
      idx += 1
    }
    members(30).setCodec(recordMessage)
    members(31).setCodec(variantMessage)
    members(32).setCodec(sequenceMessage)
    members(33).setCodec(mapMessage)
    members(34).setCodec(WellKnownCodecs.empty)
    recordTable.slots(0).setCodec(new RepeatedMessages(fieldMessage))
    fieldTable.slots(0).setCodec(ScalarCodecs.string)
    fieldTable.slots(1).setCodec(valueMessage)
    variantTable.slots(0).setCodec(ScalarCodecs.string)
    variantTable.slots(1).setCodec(valueMessage)
    sequenceTable.slots(0).setCodec(new RepeatedMessages(valueMessage))
    mapTable.slots(0).setCodec(new RepeatedMessages(entryMessage))
    entryTable.slots(0).setCodec(valueMessage)
    entryTable.slots(1).setCodec(valueMessage)
    valueTable.init(ValueRegisters)
    recordTable.init(SecondObject)
    fieldTable.init(RegisterOffset(objects = 2))
    variantTable.init(RegisterOffset(objects = 2))
    sequenceTable.init(SecondObject)
    mapTable.init(SecondObject)
    entryTable.init(RegisterOffset(objects = 2))
    valueDef.oneofMembers = fieldDefs(valueTable)
    recordDef.fields = fieldDefs(recordTable)
    fieldDef.fields = fieldDefs(fieldTable)
    variantDef.fields = fieldDefs(variantTable)
    sequenceDef.fields = fieldDefs(sequenceTable)
    mapDef.fields = fieldDefs(mapTable)
    entryDef.fields = fieldDefs(entryTable)
    valueMessage
  }

  /**
   * The descriptors of the slots of `table`, whose names are the field names of
   * 4.10 as they are.
   */
  private[this] def fieldDefs(table: SlotTable): IndexedSeq[FieldDef] =
    table.slots.toIndexedSeq.map(slot => FieldDef(slot.name, slot.number, slot.codec.fieldLabel, slot.codec.descriptor))

  /** A message of the family, keyed and named by `messageDef`. */
  private[this] abstract class FamilyMessage[A](table: SlotTable, val messageDef: MessageDef)
      extends SlotMessageCodec[A](table) {
    private[protobuf] val typeId: TypeId[?] = messageDef.key.typeId

    private[protobuf] val descriptor: ProtoType = ProtoType.MessageRef(messageDef)
  }

  /**
   * `DynamicValue`: a root message (4.1) that fails with `No case of
   * zio.blocks.schema.DynamicValue is set` when no member is set and, as a
   * field, with `Missing field number N` when it is absent (7.2).
   */
  private[this] final class ValueMessage(table: SlotTable, definition: MessageDef)
      extends FamilyMessage[DynamicValue](table, definition) {
    private[this] val members = table.slots
    private[this] val noCase  = s"No case of ${this.typeId.fullName} is set"

    private[protobuf] override def isRootMessage: Boolean = true

    override def decodesEmpty: Boolean = false

    protected def finish(regs: Registers, setCase: Int): DynamicValue = (setCase: @switch) match {
      case 0                 => DynamicValue.unit
      case 1                 => primitive(new PrimitiveValue.Boolean(regs.getBoolean(ByteOffset)))
      case 2                 => primitive(new PrimitiveValue.Byte(regs.getByte(ByteOffset)))
      case 3                 => primitive(new PrimitiveValue.Short(regs.getShort(ShortOffset)))
      case 4                 => primitive(new PrimitiveValue.Int(regs.getInt(IntOffset)))
      case 5                 => primitive(new PrimitiveValue.Long(regs.getLong(LongOffset)))
      case 6                 => primitive(new PrimitiveValue.Float(regs.getFloat(IntOffset)))
      case 7                 => primitive(new PrimitiveValue.Double(regs.getDouble(LongOffset)))
      case 8                 => primitive(new PrimitiveValue.Char(regs.getChar(ShortOffset)))
      case 9                 => primitive(new PrimitiveValue.String(reference(regs).asInstanceOf[String]))
      case 10                => primitive(new PrimitiveValue.BigInt(reference(regs).asInstanceOf[BigInt]))
      case 11                => primitive(new PrimitiveValue.BigDecimal(reference(regs).asInstanceOf[BigDecimal]))
      case 12                => primitive(new PrimitiveValue.DayOfWeek(reference(regs).asInstanceOf[java.time.DayOfWeek]))
      case 13                => primitive(new PrimitiveValue.Duration(reference(regs).asInstanceOf[java.time.Duration]))
      case 14                => primitive(new PrimitiveValue.Instant(reference(regs).asInstanceOf[java.time.Instant]))
      case 15                => primitive(new PrimitiveValue.LocalDate(reference(regs).asInstanceOf[java.time.LocalDate]))
      case 16                => primitive(new PrimitiveValue.LocalDateTime(reference(regs).asInstanceOf[java.time.LocalDateTime]))
      case 17                => primitive(new PrimitiveValue.LocalTime(reference(regs).asInstanceOf[java.time.LocalTime]))
      case 18                => primitive(new PrimitiveValue.Month(reference(regs).asInstanceOf[java.time.Month]))
      case 19                => primitive(new PrimitiveValue.MonthDay(reference(regs).asInstanceOf[java.time.MonthDay]))
      case 20                => primitive(new PrimitiveValue.OffsetDateTime(reference(regs).asInstanceOf[java.time.OffsetDateTime]))
      case 21                => primitive(new PrimitiveValue.OffsetTime(reference(regs).asInstanceOf[java.time.OffsetTime]))
      case 22                => primitive(new PrimitiveValue.Period(reference(regs).asInstanceOf[java.time.Period]))
      case 23                => primitive(new PrimitiveValue.Year(reference(regs).asInstanceOf[java.time.Year]))
      case 24                => primitive(new PrimitiveValue.YearMonth(reference(regs).asInstanceOf[java.time.YearMonth]))
      case 25                => primitive(new PrimitiveValue.ZoneId(reference(regs).asInstanceOf[java.time.ZoneId]))
      case 26                => primitive(new PrimitiveValue.ZoneOffset(reference(regs).asInstanceOf[java.time.ZoneOffset]))
      case 27                => primitive(new PrimitiveValue.ZonedDateTime(reference(regs).asInstanceOf[java.time.ZonedDateTime]))
      case 28                => primitive(new PrimitiveValue.Currency(reference(regs).asInstanceOf[java.util.Currency]))
      case 29                => primitive(new PrimitiveValue.UUID(reference(regs).asInstanceOf[java.util.UUID]))
      case 30 | 31 | 32 | 33 => reference(regs).asInstanceOf[DynamicValue]
      case 34                => DynamicValue.Null
      case _                 => ProtobufReader.error(noCase)
    }

    def writeBody(x: DynamicValue, out: ProtobufWriter): Unit = (x.typeIndex: @switch) match {
      case 0 => writePrimitive(x.asInstanceOf[DynamicValue.Primitive].value, out)
      case 1 => members(30).writeValue(x, out)
      case 2 => members(31).writeValue(x, out)
      case 3 => members(32).writeValue(x, out)
      case 4 => members(33).writeValue(x, out)
      case _ => members(34).writeValue((), out)
    }

    private[this] def writePrimitive(value: PrimitiveValue, out: ProtobufWriter): Unit = {
      val index = value.typeIndex
      out.writeRaw(members(index).tagBytes)
      (index: @switch) match {
        case 0  => WellKnownCodecs.empty.writeValue((), out)
        case 1  => ScalarCodecs.boolean.writeBoolean(value.asInstanceOf[PrimitiveValue.Boolean].value, out)
        case 2  => ScalarCodecs.byte.writeByte(value.asInstanceOf[PrimitiveValue.Byte].value, out)
        case 3  => ScalarCodecs.short.writeShort(value.asInstanceOf[PrimitiveValue.Short].value, out)
        case 4  => ScalarCodecs.int32.writeInt(value.asInstanceOf[PrimitiveValue.Int].value, out)
        case 5  => ScalarCodecs.int64.writeLong(value.asInstanceOf[PrimitiveValue.Long].value, out)
        case 6  => ScalarCodecs.float.writeFloat(value.asInstanceOf[PrimitiveValue.Float].value, out)
        case 7  => ScalarCodecs.double.writeDouble(value.asInstanceOf[PrimitiveValue.Double].value, out)
        case 8  => ScalarCodecs.char.writeChar(value.asInstanceOf[PrimitiveValue.Char].value, out)
        case 9  => ScalarCodecs.string.writeValue(value.asInstanceOf[PrimitiveValue.String].value, out)
        case 10 => ScalarCodecs.bigInt.writeValue(value.asInstanceOf[PrimitiveValue.BigInt].value, out)
        case 11 => ScalarCodecs.bigDecimal.writeValue(value.asInstanceOf[PrimitiveValue.BigDecimal].value, out)
        case 12 => ScalarCodecs.dayOfWeek.writeValue(value.asInstanceOf[PrimitiveValue.DayOfWeek].value, out)
        case 13 => WellKnownCodecs.duration.writeValue(value.asInstanceOf[PrimitiveValue.Duration].value, out)
        case 14 => WellKnownCodecs.timestamp.writeValue(value.asInstanceOf[PrimitiveValue.Instant].value, out)
        case 15 => ScalarCodecs.localDate.writeValue(value.asInstanceOf[PrimitiveValue.LocalDate].value, out)
        case 16 =>
          ScalarCodecs.localDateTime.writeValue(value.asInstanceOf[PrimitiveValue.LocalDateTime].value, out)
        case 17 => ScalarCodecs.localTime.writeValue(value.asInstanceOf[PrimitiveValue.LocalTime].value, out)
        case 18 => ScalarCodecs.month.writeValue(value.asInstanceOf[PrimitiveValue.Month].value, out)
        case 19 => ScalarCodecs.monthDay.writeValue(value.asInstanceOf[PrimitiveValue.MonthDay].value, out)
        case 20 =>
          ScalarCodecs.offsetDateTime.writeValue(value.asInstanceOf[PrimitiveValue.OffsetDateTime].value, out)
        case 21 => ScalarCodecs.offsetTime.writeValue(value.asInstanceOf[PrimitiveValue.OffsetTime].value, out)
        case 22 => ScalarCodecs.period.writeValue(value.asInstanceOf[PrimitiveValue.Period].value, out)
        case 23 => ScalarCodecs.year.writeValue(value.asInstanceOf[PrimitiveValue.Year].value, out)
        case 24 => ScalarCodecs.yearMonth.writeValue(value.asInstanceOf[PrimitiveValue.YearMonth].value, out)
        case 25 => ScalarCodecs.zoneId.writeValue(value.asInstanceOf[PrimitiveValue.ZoneId].value, out)
        case 26 => ScalarCodecs.zoneOffset.writeValue(value.asInstanceOf[PrimitiveValue.ZoneOffset].value, out)
        case 27 =>
          ScalarCodecs.zonedDateTime.writeValue(value.asInstanceOf[PrimitiveValue.ZonedDateTime].value, out)
        case 28 => ScalarCodecs.currency.writeValue(value.asInstanceOf[PrimitiveValue.Currency].value, out)
        case _  => ScalarCodecs.uuid.writeValue(value.asInstanceOf[PrimitiveValue.UUID].value, out)
      }
    }

    private[this] def primitive(value: PrimitiveValue): DynamicValue = new DynamicValue.Primitive(value)

    private[this] def reference(regs: Registers): AnyRef = regs.getObject(ObjectOffset)
  }

  /**
   * `DynamicRecord { repeated DynamicField fields = 1; }`, whose fields are
   * `(name, value)` pairs.
   */
  private[this] final class RecordMessage(table: SlotTable, definition: MessageDef)
      extends FamilyMessage[DynamicValue.Record](table, definition) {
    private[this] val fields = table.slots(0)

    protected def finish(regs: Registers, setCase: Int): DynamicValue.Record =
      new DynamicValue.Record(regs.getObject(ObjectOffset).asInstanceOf[Chunk[(String, DynamicValue)]])

    def writeBody(x: DynamicValue.Record, out: ProtobufWriter): Unit = fields.writeValue(x.fields, out)
  }

  /**
   * `DynamicField { string name = 1; DynamicValue value = 2; }`, a field of a
   * record as a `(name, value)` pair.
   */
  private[this] final class FieldMessage(table: SlotTable, definition: MessageDef)
      extends FamilyMessage[(String, DynamicValue)](table, definition) {
    private[this] val name  = table.slots(0)
    private[this] val value = table.slots(1)

    protected def finish(regs: Registers, setCase: Int): (String, DynamicValue) =
      (regs.getObject(ObjectOffset).asInstanceOf[String], regs.getObject(SecondObject).asInstanceOf[DynamicValue])

    def writeBody(x: (String, DynamicValue), out: ProtobufWriter): Unit = {
      name.writeValue(x._1, out)
      value.writeValue(x._2, out)
    }
  }

  /** `DynamicVariant { string case_name = 1; DynamicValue value = 2; }`. */
  private[this] final class VariantMessage(table: SlotTable, definition: MessageDef)
      extends FamilyMessage[DynamicValue.Variant](table, definition) {
    private[this] val caseName = table.slots(0)
    private[this] val value    = table.slots(1)

    protected def finish(regs: Registers, setCase: Int): DynamicValue.Variant = new DynamicValue.Variant(
      regs.getObject(ObjectOffset).asInstanceOf[String],
      regs.getObject(SecondObject).asInstanceOf[DynamicValue]
    )

    def writeBody(x: DynamicValue.Variant, out: ProtobufWriter): Unit = {
      caseName.writeValue(x.caseNameValue, out)
      value.writeValue(x.value, out)
    }
  }

  /** `DynamicSequence { repeated DynamicValue elements = 1; }`. */
  private[this] final class SequenceMessage(table: SlotTable, definition: MessageDef)
      extends FamilyMessage[DynamicValue.Sequence](table, definition) {
    private[this] val elements = table.slots(0)

    protected def finish(regs: Registers, setCase: Int): DynamicValue.Sequence =
      new DynamicValue.Sequence(regs.getObject(ObjectOffset).asInstanceOf[Chunk[DynamicValue]])

    def writeBody(x: DynamicValue.Sequence, out: ProtobufWriter): Unit = elements.writeValue(x.elements, out)
  }

  /**
   * `DynamicMap { repeated DynamicEntry entries = 1; }`, whose entries are
   * `(key, value)` pairs.
   */
  private[this] final class MapMessage(table: SlotTable, definition: MessageDef)
      extends FamilyMessage[DynamicValue.Map](table, definition) {
    private[this] val entries = table.slots(0)

    protected def finish(regs: Registers, setCase: Int): DynamicValue.Map =
      new DynamicValue.Map(regs.getObject(ObjectOffset).asInstanceOf[Chunk[(DynamicValue, DynamicValue)]])

    def writeBody(x: DynamicValue.Map, out: ProtobufWriter): Unit = entries.writeValue(x.entries, out)
  }

  /**
   * `DynamicEntry { DynamicValue key = 1; DynamicValue value = 2; }`, an entry
   * of a map as a `(key, value)` pair.
   */
  private[this] final class EntryMessage(table: SlotTable, definition: MessageDef)
      extends FamilyMessage[(DynamicValue, DynamicValue)](table, definition) {
    private[this] val key   = table.slots(0)
    private[this] val value = table.slots(1)

    protected def finish(regs: Registers, setCase: Int): (DynamicValue, DynamicValue) =
      (regs.getObject(ObjectOffset).asInstanceOf[DynamicValue], regs.getObject(SecondObject).asInstanceOf[DynamicValue])

    def writeBody(x: (DynamicValue, DynamicValue), out: ProtobufWriter): Unit = {
      key.writeValue(x._1, out)
      value.writeValue(x._2, out)
    }
  }

  /**
   * A `repeated` field of messages of the family. Each element is decoded when
   * its tag is read, as the elements of every repeated message field are, and
   * an element's error gets no path segment. The elements keep their order.
   */
  private[this] final class RepeatedMessages[A](element: MessageCodec[A]) extends FieldCodec[Chunk[A]] {
    private[protobuf] def kind: Int = CodecKind.Repeated

    private[protobuf] def typeId: TypeId[?] = element.typeId

    private[protobuf] def descriptor: ProtoType = element.descriptor

    private[protobuf] override def fieldLabel: FieldLabel = FieldLabel.Repeated

    def writeWireType: Int = WireType.LEN

    def accepts(wireType: Int): Boolean = wireType == WireType.LEN

    def writeField(x: Chunk[A], tagBytes: Array[Byte], out: ProtobufWriter): Unit = {
      val it = x.iterator
      while (it.hasNext) {
        out.writeRaw(tagBytes)
        element.writeValue(it.next(), out)
      }
    }

    def begin(): AnyRef = ChunkBuilder.make[A]()

    def accept(state: AnyRef, wireType: Int, in: ProtobufReader): AnyRef = {
      val builder = state.asInstanceOf[ChunkBuilder[A]]
      builder.addOne(element.readValue(in))
      builder
    }

    def end(state: AnyRef): Chunk[A] =
      if (state eq null) Chunk.empty
      else state.asInstanceOf[ChunkBuilder[A]].result()
  }
}
