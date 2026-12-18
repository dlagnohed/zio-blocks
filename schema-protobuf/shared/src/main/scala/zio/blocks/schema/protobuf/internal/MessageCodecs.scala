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

import zio.blocks.schema.DynamicOptic
import zio.blocks.schema.binding.{Binding, Discriminator, MapDeconstructor, RegisterOffset, Registers}
import zio.blocks.schema.protobuf.ProtobufCodec
import zio.blocks.typeid.TypeId
import java.time.{Duration, Instant}
import scala.annotation.switch
import scala.util.control.NonFatal

/**
 * A codec of an embedded message: a slot table plus a `finish` step. Its parent
 * always defers and merges it (7.3). `writeBody` and `readBody` write and read
 * the message body; `writeValue` and `readValue` add the length and, when the
 * body is read at once (a repeated element or a map entry), a nesting level.
 */
private[protobuf] abstract class MessageCodec[A] extends SingularCodec[A] {
  final def wireType: Int = WireType.LEN

  final def packable: Boolean = false

  final def hasZero: Boolean = false

  final def isZero(x: A): Boolean = false

  final def zeroValue: A = null.asInstanceOf[A]

  private[protobuf] def kind: Int = CodecKind.Message

  private[protobuf] override def mergeTarget: MessageCodec[Any] = this.asInstanceOf[MessageCodec[Any]]

  private[protobuf] override def absentRule: Int = if (decodesEmpty) Absent.Message else Absent.Missing

  /**
   * Whether an absent field of this message decodes from zero bytes (records,
   * wrappers, entries and well-known types) rather than failing with
   * `Missing field number N` (`oneof` variants, `Either` and `DynamicValue`).
   */
  def decodesEmpty: Boolean = true

  /**
   * The definition of the message in the generated file, or `null` for a
   * well-known type.
   */
  def messageDef: MessageDef

  def writeBody(x: A, out: ProtobufWriter): Unit

  def readBody(in: ProtobufReader): A

  final def writeValue(x: A, out: ProtobufWriter): Unit = {
    val mark = out.beginLength()
    writeBody(x, out)
    out.endLength(mark)
  }

  final def readValue(in: ProtobufReader): A = {
    val len = in.readLength()
    in.enterMessage(len)
    val value = readBody(in)
    in.exitMessage()
    value
  }
}

/**
 * Moves a value in and out of `Registers` by its type tag (`Reflect.typeTag`):
 * 0 for a reference, 1 to 8 for `Int`, `Long`, `Float`, `Double`, `Boolean`,
 * `Byte`, `Char` and `Short`, and 9 for `Unit`, which takes no register.
 */
private[protobuf] object RegisterAccess {
  def store(regs: Registers, offset: RegisterOffset.RegisterOffset, typeTag: Int, value: Any): Unit =
    (typeTag: @switch) match {
      case 0 => regs.setObject(offset, value.asInstanceOf[AnyRef])
      case 1 => regs.setInt(offset, value.asInstanceOf[Int])
      case 2 => regs.setLong(offset, value.asInstanceOf[Long])
      case 3 => regs.setFloat(offset, value.asInstanceOf[Float])
      case 4 => regs.setDouble(offset, value.asInstanceOf[Double])
      case 5 => regs.setBoolean(offset, value.asInstanceOf[Boolean])
      case 6 => regs.setByte(offset, value.asInstanceOf[Byte])
      case 7 => regs.setChar(offset, value.asInstanceOf[Char])
      case 8 => regs.setShort(offset, value.asInstanceOf[Short])
      case _ => ()
    }

  def load(regs: Registers, offset: RegisterOffset.RegisterOffset, typeTag: Int): Any = (typeTag: @switch) match {
    case 0 => regs.getObject(offset)
    case 1 => regs.getInt(offset)
    case 2 => regs.getLong(offset)
    case 3 => regs.getFloat(offset)
    case 4 => regs.getDouble(offset)
    case 5 => regs.getBoolean(offset)
    case 6 => regs.getByte(offset)
    case 7 => regs.getChar(offset)
    case 8 => regs.getShort(offset)
    case _ => ()
  }
}

/**
 * One entry of a message's slot table, in declaration order. The deriver
 * creates it with the field's number, Scala name, error span (`null` when the
 * slot adds no path segment), `oneof` case (-1 for none), register and type
 * tag, whether a zero value is written (`oneof` members and `map<>` entry
 * fields) and the Scala default (`FieldSlot.NoDefault` for none). `setCodec`
 * stores the codec once it is forced, and `SlotTable#init` derives the rest.
 */
private[protobuf] final class FieldSlot(
  val number: Int,
  val name: String,
  val span: DynamicOptic.Node,
  val caseIndex: Int,
  val regOffset: RegisterOffset.RegisterOffset,
  val typeTag: Int,
  val writesZero: Boolean,
  val default: Any
) {
  private[this] var _codec: ProtobufCodec[Any] = null

  /** The position of the slot in its table. */
  var index: Int = -1

  /** The slot's position among the table's message slots, or -1. */
  var mergeIndex: Int = -1

  /** The extra object register of a non-singular slot's accumulator, or -1. */
  var accIndex: Int = -1

  var tagBytes: Array[Byte] = null

  /** The codec as a singular codec, or `null` for a non-singular one. */
  var singular: SingularCodec[Any] = null

  /** The codec as a non-singular codec, or `null` for a singular one. */
  var field: FieldCodec[Any] = null

  /** The innermost message codec of a message slot, or `null`. */
  var target: MessageCodec[Any] = null

  var absentRule: Int = Absent.Missing

  /**
   * On the value slot of a map entry, the entry's key slot: an error of the
   * value then reports the key, when the key came first (`EntryValueError`).
   */
  var keySlot: FieldSlot = null

  private[this] var alwaysWrite: Boolean                     = false
  private[this] var zeroIsBlank: Boolean                     = false
  private[this] var accOffset: RegisterOffset.RegisterOffset = 0L

  def codec: ProtobufCodec[Any] = _codec

  def setCodec(codec: ProtobufCodec[?]): Unit = _codec = codec.asInstanceOf[ProtobufCodec[Any]]

  def hasDefault: Boolean = default.asInstanceOf[AnyRef] ne FieldSlot.NoDefault

  private[internal] def init(index: Int, mergeIndex: Int, accIndex: Int): Unit = {
    this.index = index
    this.mergeIndex = mergeIndex
    this.accIndex = accIndex
    val codec = _codec
    if (codec.isInstanceOf[SingularCodec[?]]) {
      singular = codec.asInstanceOf[SingularCodec[Any]]
      tagBytes = WireType.tagBytes(number, singular.wireType)
      alwaysWrite = writesZero || !singular.hasZero
      zeroIsBlank = typeTag >= 1 && typeTag <= 8 && codec.isInstanceOf[ScalarCodec[?]]
    } else {
      field = codec.asInstanceOf[FieldCodec[Any]]
      tagBytes = WireType.tagBytes(number, field.writeWireType)
    }
    target = codec.mergeTarget
    absentRule = codec.absentRule
    accOffset = accIndex.toLong
  }

  def accepts(wireType: Int): Boolean =
    if (singular ne null) wireType == singular.wireType
    else if (target ne null) wireType == WireType.LEN
    else field.accepts(wireType)

  /** Reads one record of a singular scalar or enum slot into its register. */
  def readInto(regs: Registers, in: ProtobufReader): Unit = {
    val c = singular
    (typeTag: @switch) match {
      case 0 => regs.setObject(regOffset, c.readValue(in).asInstanceOf[AnyRef])
      case 1 => regs.setInt(regOffset, c.readInt(in))
      case 2 => regs.setLong(regOffset, c.readLong(in))
      case 3 => regs.setFloat(regOffset, c.readFloat(in))
      case 4 => regs.setDouble(regOffset, c.readDouble(in))
      case 5 => regs.setBoolean(regOffset, c.readBoolean(in))
      case 6 => regs.setByte(regOffset, c.readByte(in))
      case 7 => regs.setChar(regOffset, c.readChar(in))
      case 8 => regs.setShort(regOffset, c.readShort(in))
      case _ => c.readValue(in): Unit
    }
  }

  /** Reads one record of a non-singular slot into its accumulator. */
  def accumulate(regs: Registers, wireType: Int, in: ProtobufReader): Unit = {
    var state = regs.getObject(accOffset)
    if (state eq null) state = field.begin()
    regs.setObject(accOffset, field.accept(state, wireType, in))
  }

  /** Stores the value of a non-singular slot from its accumulator. */
  def finishAccumulator(regs: Registers): Unit = store(regs, field.end(regs.getObject(accOffset)))

  /**
   * Stores the absent value of a slot that had no record, by `absentRule`
   * (7.2).
   */
  def storeAbsent(regs: Registers, in: ProtobufReader): Unit = absentRule match {
    case Absent.Zero    => if (!zeroIsBlank) store(regs, singular.zeroValue)
    case Absent.Message =>
      if (hasDefault) store(regs, default)
      else {
        in.enterEmpty()
        val value = _codec.readMerged(in)
        in.exitMessage()
        store(regs, value)
      }
    case Absent.Missing =>
      if (hasDefault) store(regs, default)
      else ProtobufReader.error(s"Missing field number $number")
    case _ => store(regs, field.end(null))
  }

  /** Stores `value` in the slot's register, by type tag. */
  def store(regs: Registers, value: Any): Unit = RegisterAccess.store(regs, regOffset, typeTag, value)

  /** The value in the slot's register, by type tag, with a primitive boxed. */
  def load(regs: Registers): Any = RegisterAccess.load(regs, regOffset, typeTag)

  /**
   * Writes the slot's value from its register, with implicit presence where it
   * applies.
   */
  def write(regs: Registers, out: ProtobufWriter): Unit = {
    val c = singular
    (typeTag: @switch) match {
      case 0 => writeValue(regs.getObject(regOffset), out)
      case 1 =>
        val v = regs.getInt(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroInt(v)) {
          out.writeRaw(tagBytes)
          c.writeInt(v, out)
        }
      case 2 =>
        val v = regs.getLong(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroLong(v)) {
          out.writeRaw(tagBytes)
          c.writeLong(v, out)
        }
      case 3 =>
        val v = regs.getFloat(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroFloat(v)) {
          out.writeRaw(tagBytes)
          c.writeFloat(v, out)
        }
      case 4 =>
        val v = regs.getDouble(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroDouble(v)) {
          out.writeRaw(tagBytes)
          c.writeDouble(v, out)
        }
      case 5 =>
        val v = regs.getBoolean(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroBoolean(v)) {
          out.writeRaw(tagBytes)
          c.writeBoolean(v, out)
        }
      case 6 =>
        val v = regs.getByte(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroByte(v)) {
          out.writeRaw(tagBytes)
          c.writeByte(v, out)
        }
      case 7 =>
        val v = regs.getChar(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroChar(v)) {
          out.writeRaw(tagBytes)
          c.writeChar(v, out)
        }
      case 8 =>
        val v = regs.getShort(regOffset)
        if (c eq null) field.writeField(v, tagBytes, out)
        else if (alwaysWrite || !c.isZeroShort(v)) {
          out.writeRaw(tagBytes)
          c.writeShort(v, out)
        }
      case _ => writeValue((), out)
    }
  }

  /**
   * Writes `value` as this slot's field, with implicit presence where it
   * applies.
   */
  def writeValue(value: Any, out: ProtobufWriter): Unit = {
    val c = singular
    if (c eq null) field.writeField(value, tagBytes, out)
    else if (alwaysWrite || !c.isZero(value)) {
      out.writeRaw(tagBytes)
      c.writeValue(value, out)
    }
  }

  /**
   * Rethrows `error` with the slot's span in front of its path, if the slot has
   * one.
   */
  def fail(error: Throwable): Nothing =
    if (span eq null) throw error
    else ProtobufCodec.rethrow(span, error)

  /**
   * Rethrows `error`, which this slot raised while the message loop had the
   * registers `regs` and the bits `seen` of the slots (below index 64) that
   * occurred. The value slot of a map entry whose key occurred throws an
   * `EntryValueError` with the key instead.
   */
  def fail(error: Throwable, regs: Registers, seen: Long): Nothing = {
    val key = keySlot
    if ((key ne null) && (seen & (1L << key.index)) != 0L) throw new EntryValueError(key.load(regs), error)
    else fail(error)
  }
}

private[protobuf] object FieldSlot {

  /** The `default` of a slot without a Scala default. */
  val NoDefault: AnyRef = new Object
}

/**
 * The error of a map entry's value whose key is known, which the map codec
 * reports at `.atKey(key)` instead of the entry's index. It has no stack trace.
 */
private[protobuf] final class EntryValueError(val key: Any, val cause: Throwable)
    extends Throwable(null, null, false, false)

/**
 * The slot table of a message: the slots in declaration order and what `init`
 * derives from their codecs once they are set: the register size, the message,
 * accumulator and `oneof` slots, the write order (by field number) and the
 * decode table, a direct array when the largest number is at most twice the
 * slot count plus 16, else an open-addressing hash map.
 */
private[protobuf] final class SlotTable(val slots: Array[FieldSlot]) {
  var regSize: RegisterOffset.RegisterOffset    = 0L
  var mergeCount: Int                           = 0
  var mergeSlots: Array[FieldSlot]              = null
  var accSlots: Array[FieldSlot]                = null
  var absentSlots: Array[FieldSlot]             = null
  var caseSlots: Array[FieldSlot]               = null
  var writeOrder: Array[FieldSlot]              = null
  private[this] var direct: Array[FieldSlot]    = null
  private[this] var hashKeys: Array[Int]        = null
  private[this] var hashSlots: Array[FieldSlot] = null
  private[this] var hashMask: Int               = 0

  /**
   * Derives the table's layout after every slot's codec is set. The
   * accumulators of non-singular slots take object registers appended after
   * `usedRegisters`, the registers of the binding's layout.
   */
  def init(usedRegisters: RegisterOffset.RegisterOffset): Unit = {
    val len       = slots.length
    val accBase   = RegisterOffset.getObjects(usedRegisters)
    var merges    = 0
    var accs      = 0
    var cases     = 0
    var maxNumber = 0
    var idx       = 0
    while (idx < len) {
      val slot  = slots(idx)
      val codec = slot.codec
      if (codec.mergeTarget ne null) {
        slot.init(idx, merges, -1)
        merges += 1
      } else if (codec.isInstanceOf[FieldCodec[?]]) {
        slot.init(idx, -1, accBase + accs)
        accs += 1
      } else slot.init(idx, -1, -1)
      if (slot.caseIndex >= cases) cases = slot.caseIndex + 1
      if (slot.number > maxNumber) maxNumber = slot.number
      idx += 1
    }
    mergeCount = merges
    regSize = RegisterOffset.add(usedRegisters, RegisterOffset(objects = accs))
    mergeSlots = slots.filter(_.mergeIndex >= 0)
    accSlots = slots.filter(_.accIndex >= 0)
    absentSlots = slots.filter(slot => slot.caseIndex < 0 && slot.accIndex < 0)
    caseSlots = new Array[FieldSlot](cases)
    slots.foreach(slot => if (slot.caseIndex >= 0) caseSlots(slot.caseIndex) = slot)
    writeOrder = slots.sortBy(_.number)
    if (maxNumber <= 2 * len + 16) {
      direct = new Array[FieldSlot](maxNumber + 1)
      slots.foreach(slot => direct(slot.number) = slot)
    } else {
      var capacity = 4
      while (capacity < 2 * len) capacity <<= 1
      hashMask = capacity - 1
      hashKeys = new Array[Int](capacity)
      hashSlots = new Array[FieldSlot](capacity)
      slots.foreach { slot =>
        var i = SlotTable.hash(slot.number) & hashMask
        while (hashKeys(i) != 0) i = (i + 1) & hashMask
        hashKeys(i) = slot.number
        hashSlots(i) = slot
      }
    }
  }

  /** Whether the decode table is a hash map, for tests. */
  def isHashed: Boolean = direct eq null

  /** The slot of field `number`, or `null` when the message has none. */
  def lookup(number: Int): FieldSlot = {
    val d = direct
    if (d ne null) {
      if (number < d.length) d(number)
      else null
    } else {
      val keys = hashKeys
      val mask = hashMask
      var i    = SlotTable.hash(number) & mask
      var key  = keys(i)
      while (key != 0) {
        if (key == number) return hashSlots(i)
        i = (i + 1) & mask
        key = keys(i)
      }
      null
    }
  }
}

private[protobuf] object SlotTable {
  def hash(number: Int): Int = {
    val h = number * 0x9e3779b9
    h ^ (h >>> 16)
  }
}

/**
 * A message codec that decodes with the shared loop of 9.3 over its slot table
 * and builds its value in `finish`, from the registers and the `oneof` case
 * that was set last (-1 for none).
 */
private[protobuf] abstract class SlotMessageCodec[A](val table: SlotTable) extends MessageCodec[A] {

  protected def finish(regs: Registers, setCase: Int): A

  final def readBody(in: ProtobufReader): A = {
    val table    = this.table
    val slots    = table.slots
    val regs     = Registers(table.regSize)
    val heads    = in.openRanges(table.mergeCount)
    val seenMore = if (slots.length > 64) new Array[Long]((slots.length + 63) >>> 6) else null
    var seen     = 0L
    var setCase  = -1
    var tag      = in.readTag()
    while (tag != 0) {
      val slot = table.lookup(tag >>> 3)
      if ((slot eq null) || !slot.accepts(tag & 7)) in.skipField(tag)
      else {
        val caseIndex = slot.caseIndex
        if (caseIndex >= 0 && caseIndex != setCase) {
          if (setCase >= 0) {
            val previous = table.caseSlots(setCase)
            if (previous.mergeIndex >= 0) in.dropRanges(heads + previous.mergeIndex)
          }
          setCase = caseIndex
        }
        try {
          if (slot.mergeIndex >= 0) in.addRange(heads + slot.mergeIndex, in.readLength())
          else if (slot.accIndex < 0) slot.readInto(regs, in)
          else slot.accumulate(regs, tag & 7, in)
        } catch {
          case error if NonFatal(error) => slot.fail(error, regs, seen)
        }
        val index = slot.index
        if (seenMore eq null) seen |= 1L << index
        else seenMore(index >>> 6) |= 1L << index
      }
      tag = in.readTag()
    }
    val mergeSlots = table.mergeSlots
    var idx        = 0
    while (idx < mergeSlots.length) {
      val slot = mergeSlots(idx)
      try {
        if (in.enterRanges(heads + slot.mergeIndex)) {
          val value = slot.codec.readMerged(in)
          in.exitMessage()
          slot.store(regs, value)
        }
      } catch {
        case error if NonFatal(error) => slot.fail(error, regs, seen)
      }
      idx += 1
    }
    in.closeRanges(heads)
    val absentSlots = table.absentSlots
    idx = 0
    while (idx < absentSlots.length) {
      val slot    = absentSlots(idx)
      val index   = slot.index
      val wasSeen =
        if (seenMore eq null) (seen & (1L << index)) != 0L
        else (seenMore(index >>> 6) & (1L << index)) != 0L
      if (!wasSeen) {
        if (slot.absentRule == Absent.Missing) slot.storeAbsent(regs, in)
        else {
          try slot.storeAbsent(regs, in)
          catch {
            case error if NonFatal(error) => slot.fail(error, regs, seen)
          }
        }
      }
      idx += 1
    }
    val accSlots = table.accSlots
    idx = 0
    while (idx < accSlots.length) {
      val slot = accSlots(idx)
      try slot.finishAccumulator(regs)
      catch {
        case error if NonFatal(error) => slot.fail(error, regs, seen)
      }
      idx += 1
    }
    finish(regs, setCase)
  }
}

/**
 * The layout of a record that the deriver caches for recursive records (9.5).
 */
private[protobuf] final class RecordShape(val table: SlotTable, val messageDef: MessageDef)

/** A record: a message whose fields are the record's fields. */
private[protobuf] final class RecordCodec[A](
  private[protobuf] val typeId: TypeId[?],
  table: SlotTable,
  val messageDef: MessageDef,
  binding: Binding.Record[A]
) extends SlotMessageCodec[A](table) {
  private[this] val constructor   = binding.constructor
  private[this] val deconstructor = binding.deconstructor
  private[this] val usedRegisters = deconstructor.usedRegisters

  private[protobuf] val descriptor: ProtoType = ProtoType.MessageRef(messageDef)

  private[protobuf] override def isRootMessage: Boolean = true

  protected def finish(regs: Registers, setCase: Int): A = constructor.construct(regs, 0L)

  def writeBody(x: A, out: ProtobufWriter): Unit = {
    val regs = Registers(usedRegisters)
    deconstructor.deconstruct(regs, 0L, x)
    val order = table.writeOrder
    var idx   = 0
    while (idx < order.length) {
      order(idx).write(regs, out)
      idx += 1
    }
  }
}

/**
 * A message `<Name>Value { value = 1; }` with one field that holds `inner` and
 * adds no path segment: the root wrapper of a root that is not a message of the
 * generated file (4.1), or the value wrapper of a non-singular codec in a
 * singular position (4.8). Its `value` field has the presence of a record
 * field, and zero bytes decode to the absent value of `inner`.
 */
private[protobuf] sealed abstract class WrapperCodec[A](inner: ProtobufCodec[A])
    extends SlotMessageCodec[A](WrapperCodec.tableOf(inner)) {
  private[this] val slot = table.slots(0)

  val messageDef: MessageDef = {
    val definition = new MessageDef(
      DefKey(inner.typeId, DefRole.Wrapper),
      MessageKind.Wrapper,
      ProtoModel.wrapperBaseName(inner.typeId)
    )
    definition.fields = IndexedSeq(FieldDef("value", 1, inner.fieldLabel, inner.descriptor))
    definition
  }

  private[protobuf] def typeId: TypeId[?] = inner.typeId

  private[protobuf] val descriptor: ProtoType = ProtoType.MessageRef(messageDef)

  protected def finish(regs: Registers, setCase: Int): A = regs.getObject(0L).asInstanceOf[A]

  def writeBody(x: A, out: ProtobufWriter): Unit = slot.writeValue(x, out)
}

private[protobuf] object WrapperCodec {
  def tableOf(inner: ProtobufCodec[?]): SlotTable = {
    val slot = new FieldSlot(1, "value", null, -1, 0L, 0, false, FieldSlot.NoDefault)
    slot.setCodec(inner)
    val table = new SlotTable(Array(slot))
    table.init(RegisterOffset(objects = 1))
    table
  }
}

/**
 * The root wrapper of a codec whose type is not a message of the generated file
 * (4.1).
 */
private[protobuf] final class RootWrapperCodec[A](inner: ProtobufCodec[A]) extends WrapperCodec[A](inner) {
  private[protobuf] override def isRootMessage: Boolean = true
}

/**
 * The value wrapper of a non-singular codec (an optional, repeated or map
 * codec) in a position that proto3 restricts to singular types: the element of
 * an optional or repeated field, a map key or value, or a `oneof` member (4.8).
 */
private[protobuf] final class ValueWrapperCodec[A](inner: ProtobufCodec[A]) extends WrapperCodec[A](inner)

private[protobuf] object ValueWrapperCodec {

  /** `codec` when it is singular, else `codec` in a value wrapper (4.8). */
  def singular(codec: ProtobufCodec[?]): SingularCodec[Any] = codec match {
    case singular: SingularCodec[?] => singular.asInstanceOf[SingularCodec[Any]]
    case _                          => new ValueWrapperCodec[Any](codec.asInstanceOf[ProtobufCodec[Any]])
  }
}

/**
 * A variant as a message with one `oneof value` (4.7): a slot per case,
 * numbered by `FieldNumbers.oneofCaseNumbers`, each with a register of its own
 * by type tag and the span `.when[Case]`. The member of the value's case is
 * written whatever its value, and decoding fails when no case is set.
 */
private[protobuf] final class OneofCodec[A](
  private[protobuf] val typeId: TypeId[?],
  table: SlotTable,
  val messageDef: MessageDef,
  discriminator: Discriminator[A]
) extends SlotMessageCodec[A](table) {
  private[this] val noCase = s"No case of ${typeId.fullName} is set"

  private[protobuf] val descriptor: ProtoType = ProtoType.MessageRef(messageDef)

  private[protobuf] override def isRootMessage: Boolean = true

  override def decodesEmpty: Boolean = false

  protected def finish(regs: Registers, setCase: Int): A =
    if (setCase < 0) ProtobufReader.error(noCase)
    else table.caseSlots(setCase).load(regs).asInstanceOf[A]

  def writeBody(x: A, out: ProtobufWriter): Unit = table.slots(discriminator.discriminate(x)).writeValue(x, out)
}

/**
 * `Either[A, B]` as the message `oneof value { A' left = 1; B' right = 2; }`
 * (4.7), built with `Left` and `Right`, with the spans `.when[Left]` and
 * `.when[Right]`.
 */
private[protobuf] final class EitherCodec[A](
  private[protobuf] val typeId: TypeId[?],
  table: SlotTable,
  val messageDef: MessageDef
) extends SlotMessageCodec[A](table) {
  private[this] val left   = table.slots(0)
  private[this] val right  = table.slots(1)
  private[this] val noCase = s"No case of ${typeId.fullName} is set"

  private[protobuf] val descriptor: ProtoType = ProtoType.MessageRef(messageDef)

  private[protobuf] override def isRootMessage: Boolean = true

  override def decodesEmpty: Boolean = false

  protected def finish(regs: Registers, setCase: Int): A = (setCase match {
    case 0 => new Left(left.load(regs))
    case 1 => new Right(right.load(regs))
    case _ => ProtobufReader.error(noCase)
  }).asInstanceOf[A]

  def writeBody(x: A, out: ProtobufWriter): Unit = x match {
    case l: Left[?, ?] => left.writeValue(l.value, out)
    case r             => right.writeValue(r.asInstanceOf[Right[?, ?]].value, out)
  }
}

/**
 * The entry `<Map>Entry { K' key = 1; V' value = 2; }` of a map of `typeId`
 * (4.6). `readBody` returns its registers, from which `key` and `value` read
 * the two fields; `writeBody` writes an entry (`KeyValue`) of the map's
 * deconstructor. The slots of a `map<>` entry write zero values, as
 * protobuf-java does (`writesZeroes`); those of a declared entry follow 4.3.
 */
private[protobuf] final class EntryCodec[M[_, _]](
  private[protobuf] val typeId: TypeId[?],
  table: SlotTable,
  deconstructor: MapDeconstructor[M]
) extends SlotMessageCodec[Any](table) {
  private[this] val keySlot   = table.slots(0)
  private[this] val valueSlot = table.slots(1)

  val messageDef: MessageDef = {
    val definition =
      new MessageDef(DefKey(typeId, DefRole.Entry), MessageKind.Entry, ProtoModel.entryBaseName(typeId))
    definition.fields = IndexedSeq(
      FieldDef("key", 1, keySlot.codec.fieldLabel, keySlot.codec.descriptor),
      FieldDef("value", 2, valueSlot.codec.fieldLabel, valueSlot.codec.descriptor)
    )
    definition
  }

  private[protobuf] val descriptor: ProtoType = ProtoType.MessageRef(messageDef)

  /** The Protobuf type of the key. */
  def keyDescriptor: ProtoType = keySlot.codec.descriptor

  /** The Protobuf type of the value. */
  def valueDescriptor: ProtoType = valueSlot.codec.descriptor

  /** The key of the entry whose registers `readBody` returned. */
  def key(regs: Registers): Any = keySlot.load(regs)

  /** The value of the entry whose registers `readBody` returned. */
  def value(regs: Registers): Any = valueSlot.load(regs)

  protected def finish(regs: Registers, setCase: Int): Any = regs

  def writeBody(x: Any, out: ProtobufWriter): Unit = {
    val kv = x.asInstanceOf[deconstructor.KeyValue[Any, Any]]
    keySlot.writeValue(deconstructor.getKey(kv), out)
    valueSlot.writeValue(deconstructor.getValue(kv), out)
  }
}

private[protobuf] object EntryCodec {

  /**
   * The slot table of an entry whose key has the type tag `keyTag` and takes
   * `keyRegisters`, followed by the value's register.
   */
  def tableOf(
    key: ProtobufCodec[?],
    keyTag: Int,
    keyRegisters: RegisterOffset.RegisterOffset,
    value: ProtobufCodec[?],
    valueTag: Int,
    valueRegisters: RegisterOffset.RegisterOffset,
    writesZeroes: Boolean
  ): SlotTable = {
    val keySlot = new FieldSlot(1, "key", null, -1, 0L, keyTag, writesZeroes, FieldSlot.NoDefault)
    keySlot.setCodec(key)
    val valueSlot = new FieldSlot(2, "value", null, -1, keyRegisters, valueTag, writesZeroes, FieldSlot.NoDefault)
    valueSlot.setCodec(value)
    valueSlot.keySlot = keySlot
    val table = new SlotTable(Array(keySlot, valueSlot))
    table.init(RegisterOffset.add(keyRegisters, valueRegisters))
    table
  }
}

/**
 * The well-known types: `google.protobuf.Timestamp` for `Instant`,
 * `google.protobuf.Duration` for `Duration` and `google.protobuf.Empty` for
 * `Unit` (4.11). They are not defined in the generated file, so a root of one
 * of them goes through a root wrapper.
 */
private[protobuf] object WellKnownCodecs {
  private[this] val NanosOffset: RegisterOffset.RegisterOffset = RegisterOffset(longs = 1)

  private[this] def secondsNanosTable(): SlotTable = {
    val seconds = new FieldSlot(1, "seconds", null, -1, 0L, 2, false, FieldSlot.NoDefault)
    seconds.setCodec(ScalarCodecs.int64)
    val nanos = new FieldSlot(2, "nanos", null, -1, NanosOffset, 1, false, FieldSlot.NoDefault)
    nanos.setCodec(ScalarCodecs.int32)
    val table = new SlotTable(Array(seconds, nanos))
    table.init(RegisterOffset(longs = 1, ints = 1))
    table
  }

  private[this] def writeSecondsNanos(seconds: Long, nanos: Int, out: ProtobufWriter): Unit = {
    if (seconds != 0L) {
      out.writeByte(0x08)
      out.writeVarint64(seconds)
    }
    if (nanos != 0) {
      out.writeByte(0x10)
      out.writeInt32(nanos)
    }
  }

  val timestamp: MessageCodec[Instant] = new SlotMessageCodec[Instant](secondsNanosTable()) {
    def messageDef: MessageDef = null

    private[protobuf] def typeId: TypeId[?] = TypeId.instant

    private[protobuf] def descriptor: ProtoType = ProtoType.Timestamp

    protected def finish(regs: Registers, setCase: Int): Instant =
      Instant.ofEpochSecond(regs.getLong(0L), regs.getInt(NanosOffset).toLong)

    def writeBody(x: Instant, out: ProtobufWriter): Unit = writeSecondsNanos(x.getEpochSecond, x.getNano, out)
  }

  val duration: MessageCodec[Duration] = new SlotMessageCodec[Duration](secondsNanosTable()) {
    def messageDef: MessageDef = null

    private[protobuf] def typeId: TypeId[?] = TypeId.duration

    private[protobuf] def descriptor: ProtoType = ProtoType.Duration

    protected def finish(regs: Registers, setCase: Int): Duration =
      Duration.ofSeconds(regs.getLong(0L), regs.getInt(NanosOffset).toLong)

    def writeBody(x: Duration, out: ProtobufWriter): Unit = {
      val seconds = x.getSeconds
      val nanos   = x.getNano
      if (seconds < 0L && nanos > 0) writeSecondsNanos(seconds + 1L, nanos - 1000000000, out)
      else writeSecondsNanos(seconds, nanos, out)
    }
  }

  val empty: MessageCodec[Unit] = new SlotMessageCodec[Unit]({
    val table = new SlotTable(new Array[FieldSlot](0))
    table.init(0L)
    table
  }) {
    def messageDef: MessageDef = null

    private[protobuf] def typeId: TypeId[?] = TypeId.unit

    private[protobuf] def descriptor: ProtoType = ProtoType.Empty

    protected def finish(regs: Registers, setCase: Int): Unit = ()

    def writeBody(x: Unit, out: ProtobufWriter): Unit = ()
  }
}
