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

import zio.blocks.chunk.Chunk
import zio.blocks.schema.{DynamicOptic, DynamicValue}
import zio.blocks.schema.binding.{
  Constructor,
  Deconstructor,
  Discriminator,
  MapConstructor,
  MapDeconstructor,
  Matcher,
  Registers,
  SeqConstructor,
  SeqDeconstructor
}
import zio.blocks.schema.binding.SeqDeconstructor.SpecializedIndexed
import zio.blocks.schema.protobuf.ProtobufCodec
import zio.blocks.typeid.TypeId
import scala.annotation.switch
import scala.collection.immutable.ArraySeq
import scala.reflect.ClassTag
import scala.util.control.NonFatal

/**
 * A codec of a value that is zero or more field records on the wire: an
 * optional, a repeated field or a map. `writeField` writes all of its records,
 * each behind `tagBytes`, the tag of the field number with `writeWireType`.
 * Decoding accumulates the records of a field in a state, which the message
 * loop keeps in an extra object register: before the first record it calls
 * `begin`, for each record `accept`, which reads the record whose tag had
 * `wireType` and returns the new state, and after the last tag `end`, which
 * turns the state into the value. `end(null)` gives the absent value.
 */
private[protobuf] abstract class FieldCodec[A] extends ProtobufCodec[A] {

  /** The wire type of the records that `writeField` writes. */
  def writeWireType: Int

  /** Whether a record of this field may have `wireType`. */
  def accepts(wireType: Int): Boolean

  def writeField(x: A, tagBytes: Array[Byte], out: ProtobufWriter): Unit

  def begin(): AnyRef

  def accept(state: AnyRef, wireType: Int, in: ProtobufReader): AnyRef

  def end(state: AnyRef): A

  private[protobuf] def absentRule: Int = Absent.End
}

/**
 * The state of a repeated or map field while it is decoded: its builder and the
 * number of elements or entries added, the index of the next one's errors.
 */
private[protobuf] final class Accumulator(val builder: Any) {
  var count: Int = 0
}

/**
 * `Option` or `Maybe` as a proto3 `optional` field (4.4). `None`/`Absent` is
 * `none` and writes nothing. `Some`/`Present` is written whatever its value:
 * the second case's record binding (`constructor`, `deconstructor`) builds it
 * and takes it apart, with the element in the register of `typeTag` at offset
 * 0, and `present` gets the case's value out of a variant value. With a message
 * element every slot of this codec is a message slot, which `readMerged`
 * decodes; otherwise the state is the registers of the last occurrence. An
 * error of the element gets `span` (`.when[Some]` or `.when[Present]`).
 */
private[protobuf] final class OptionalCodec[A](
  private[protobuf] val typeId: TypeId[?],
  element: SingularCodec[Any],
  typeTag: Int,
  none: A,
  discriminator: Discriminator[A],
  present: Matcher[?],
  constructor: Constructor[?],
  deconstructor: Deconstructor[?],
  span: DynamicOptic.Node
) extends FieldCodec[A] {
  private[this] val usedRegisters = constructor.usedRegisters
  private[this] val build         = constructor.asInstanceOf[Constructor[A]]
  private[this] val takeApart     = deconstructor.asInstanceOf[Deconstructor[Any]]

  private[protobuf] def kind: Int = CodecKind.Optional

  private[protobuf] val descriptor: ProtoType = element.descriptor

  private[protobuf] override def fieldLabel: FieldLabel = FieldLabel.Optional

  private[protobuf] override val mergeTarget: MessageCodec[Any] = element.mergeTarget

  def writeWireType: Int = element.wireType

  def accepts(wireType: Int): Boolean = wireType == element.wireType

  def writeField(x: A, tagBytes: Array[Byte], out: ProtobufWriter): Unit =
    if (discriminator.discriminate(x) != 0) {
      val regs = Registers(usedRegisters)
      takeApart.deconstruct(regs, 0L, present.downcastOrNull(x))
      out.writeRaw(tagBytes)
      val e = element
      (typeTag: @switch) match {
        case 0 => e.writeValue(regs.getObject(0L), out)
        case 1 => e.writeInt(regs.getInt(0L), out)
        case 2 => e.writeLong(regs.getLong(0L), out)
        case 3 => e.writeFloat(regs.getFloat(0L), out)
        case 4 => e.writeDouble(regs.getDouble(0L), out)
        case 5 => e.writeBoolean(regs.getBoolean(0L), out)
        case 6 => e.writeByte(regs.getByte(0L), out)
        case 7 => e.writeChar(regs.getChar(0L), out)
        case 8 => e.writeShort(regs.getShort(0L), out)
        case _ => e.writeValue((), out)
      }
    }

  def begin(): AnyRef = Registers(usedRegisters)

  // A `Unit` element (type tag 9) is the message `google.protobuf.Empty`, so it never accumulates.
  def accept(state: AnyRef, wireType: Int, in: ProtobufReader): AnyRef = {
    val regs = state.asInstanceOf[Registers]
    val e    = element
    try {
      (typeTag: @switch) match {
        case 0 => regs.setObject(0L, e.readValue(in).asInstanceOf[AnyRef])
        case 1 => regs.setInt(0L, e.readInt(in))
        case 2 => regs.setLong(0L, e.readLong(in))
        case 3 => regs.setFloat(0L, e.readFloat(in))
        case 4 => regs.setDouble(0L, e.readDouble(in))
        case 5 => regs.setBoolean(0L, e.readBoolean(in))
        case 6 => regs.setByte(0L, e.readByte(in))
        case 7 => regs.setChar(0L, e.readChar(in))
        case _ => regs.setShort(0L, e.readShort(in))
      }
    } catch {
      case error if NonFatal(error) => ProtobufCodec.rethrow(span, error)
    }
    regs
  }

  def end(state: AnyRef): A =
    if (state eq null) none
    else build.construct(state.asInstanceOf[Registers], 0L)

  private[protobuf] override def readMerged(in: ProtobufReader): Any = {
    val regs = Registers(usedRegisters)
    try RegisterAccess.store(regs, 0L, typeTag, element.readMerged(in))
    catch {
      case error if NonFatal(error) => ProtobufCodec.rethrow(span, error)
    }
    build.construct(regs, 0L)
  }
}

/**
 * A sequence as a proto3 `repeated` field of `element`, a singular codec (4.5).
 * A packable element (a VARINT, I32 or I64 scalar, or an enum) is written in
 * one packed LEN record, whose length is `size * 4` or `size * 8` for fixed
 * widths and back-patched for varints; any other element is one record each.
 * Decoding accepts packed and unpacked records, mixed. The state is an
 * `Accumulator`, whose count is the index (`.at(i)`) of an element's error.
 */
private[protobuf] sealed abstract class RepeatedCodec[C[_]](
  private[protobuf] val typeId: TypeId[?],
  final val element: SingularCodec[Any],
  final val constructor: SeqConstructor[C],
  final val deconstructor: SeqDeconstructor[C]
) extends FieldCodec[C[Any]] {
  private[this] val elementWireType = element.wireType
  private[this] val packed          = element.packable
  private[this] val width           =
    if (elementWireType == WireType.I32) 4
    else if (elementWireType == WireType.I64) 8
    else 0

  private[protobuf] def kind: Int = CodecKind.Repeated

  private[protobuf] val descriptor: ProtoType = element.descriptor

  private[protobuf] override def fieldLabel: FieldLabel = FieldLabel.Repeated

  /** A new builder of the collection. */
  protected def newBuilder(): Any

  /** Reads one element and adds it to `builder`. */
  protected def add(builder: Any, in: ProtobufReader): Unit

  /**
   * Writes the `size` elements of `x` without tags, as the body of a packed
   * record.
   */
  protected def writeElements(x: C[Any], size: Int, out: ProtobufWriter): Unit

  /** The collection of the elements added to `builder`. */
  protected def result(builder: Any): C[Any]

  /** The empty collection, the absent value. */
  protected def empty: C[Any]

  final def writeWireType: Int = WireType.LEN

  final def accepts(wireType: Int): Boolean = wireType == elementWireType || (packed && wireType == WireType.LEN)

  final def writeField(x: C[Any], tagBytes: Array[Byte], out: ProtobufWriter): Unit = {
    val size = deconstructor.size(x)
    if (size > 0) {
      if (packed) {
        out.writeRaw(tagBytes)
        if (width != 0) {
          out.writeVarint32(size * width)
          writeElements(x, size, out)
        } else {
          val mark = out.beginLength()
          writeElements(x, size, out)
          out.endLength(mark)
        }
      } else {
        val it = deconstructor.deconstruct(x)
        while (it.hasNext) {
          out.writeRaw(tagBytes)
          element.writeValue(it.next(), out)
        }
      }
    }
  }

  final def begin(): AnyRef = new Accumulator(newBuilder())

  final def accept(state: AnyRef, wireType: Int, in: ProtobufReader): AnyRef = {
    val acc = state.asInstanceOf[Accumulator]
    if (wireType == elementWireType) addOne(acc, in)
    else {
      val len = in.readLength()
      if (width != 0 && len % width != 0) {
        ProtobufReader.error(s"Packed fixed${width << 3} field length $len is not a multiple of $width")
      }
      val old = in.pushLimit(len)
      while (in.remaining > 0) addOne(acc, in)
      in.popLimit(old)
    }
    acc
  }

  final def end(state: AnyRef): C[Any] =
    if (state eq null) empty
    else result(state.asInstanceOf[Accumulator].builder)

  private[this] def addOne(acc: Accumulator, in: ProtobufReader): Unit = {
    val index = acc.count
    try add(acc.builder, in)
    catch {
      case error if NonFatal(error) => ProtobufCodec.rethrow(new DynamicOptic.Node.AtIndex(index), error)
    }
    acc.count = index + 1
  }
}

private[protobuf] object RepeatedCodec {

  /**
   * The repeated codec of `element`, whose Scala type has the type tag
   * `typeTag`: the specialized one for a `Boolean`, `Short`, `Char`, `Float` or
   * `Double` scalar and for the `Int` and `Long` codecs (`IntScalarCodec`,
   * `LongScalarCodec`), else the generic one, which builds an array of
   * `elementClassTag`, or of the primitive type of `typeTag`.
   */
  def apply[C[_]](
    typeId: TypeId[?],
    element: SingularCodec[Any],
    typeTag: Int,
    elementClassTag: ClassTag[?],
    constructor: SeqConstructor[C],
    deconstructor: SeqDeconstructor[C]
  ): RepeatedCodec[C] = {
    val specialized = (typeTag: @switch) match {
      case 1                 => element.isInstanceOf[IntScalarCodec]
      case 2                 => element.isInstanceOf[LongScalarCodec]
      case 3 | 4 | 5 | 7 | 8 => element.isInstanceOf[ScalarCodec[?]]
      case _                 => false
    }
    if (specialized) new PrimitiveRepeatedCodec[C](typeId, element, typeTag, constructor, deconstructor)
    else new GenericRepeatedCodec[C](typeId, element, classTagOf(typeTag, elementClassTag), constructor, deconstructor)
  }

  /**
   * The `ClassTag` of the primitive type of `typeTag`, or `default` for any
   * other type tag.
   */
  def classTagOf(typeTag: Int, default: ClassTag[?]): ClassTag[Any] = ((typeTag: @switch) match {
    case 1 => ClassTag.Int
    case 2 => ClassTag.Long
    case 3 => ClassTag.Float
    case 4 => ClassTag.Double
    case 5 => ClassTag.Boolean
    case 6 => ClassTag.Byte
    case 7 => ClassTag.Char
    case 8 => ClassTag.Short
    case _ => default
  }).asInstanceOf[ClassTag[Any]]
}

/** A repeated field of any singular element, which moves elements boxed. */
private[protobuf] final class GenericRepeatedCodec[C[_]](
  typeId: TypeId[?],
  element: SingularCodec[Any],
  classTag: ClassTag[Any],
  constructor: SeqConstructor[C],
  deconstructor: SeqDeconstructor[C]
) extends RepeatedCodec[C](typeId, element, constructor, deconstructor) {
  protected val empty: C[Any] = constructor.empty[Any](using classTag)

  protected def newBuilder(): Any = constructor.newBuilder[Any]()(using classTag)

  protected def add(builder: Any, in: ProtobufReader): Unit =
    constructor.add(builder.asInstanceOf[constructor.Builder[Any]], element.readValue(in))

  protected def writeElements(x: C[Any], size: Int, out: ProtobufWriter): Unit = {
    val it = deconstructor.deconstruct(x)
    while (it.hasNext) element.writeValue(it.next(), out)
  }

  protected def result(builder: Any): C[Any] = constructor.result(builder.asInstanceOf[constructor.Builder[Any]])
}

/**
 * A repeated field of a primitive element of the type tag `typeTag` (1 to 5, 7
 * or 8), which always calls the element codec's unboxed methods, adds with
 * `SeqConstructor#addInt` and its siblings, and reads an array-backed
 * collection by index (`SpecializedIndexed`).
 */
private[protobuf] final class PrimitiveRepeatedCodec[C[_]](
  typeId: TypeId[?],
  element: SingularCodec[Any],
  typeTag: Int,
  constructor: SeqConstructor[C],
  deconstructor: SeqDeconstructor[C]
) extends RepeatedCodec[C](typeId, element, constructor, deconstructor) {
  private[this] val classTag = RepeatedCodec.classTagOf(typeTag, ClassTag.Any)
  private[this] val indexed  = deconstructor match {
    case d: SpecializedIndexed[C] @unchecked => d
    case _                                   => null
  }

  protected val empty: C[Any] = constructor.empty[Any](using classTag)

  protected def newBuilder(): Any = constructor.newBuilder[Any]()(using classTag)

  protected def add(builder: Any, in: ProtobufReader): Unit = {
    val c = constructor
    val e = element
    (typeTag: @switch) match {
      case 1 => c.addInt(builder.asInstanceOf[c.Builder[Int]], e.readInt(in))
      case 2 => c.addLong(builder.asInstanceOf[c.Builder[Long]], e.readLong(in))
      case 3 => c.addFloat(builder.asInstanceOf[c.Builder[Float]], e.readFloat(in))
      case 4 => c.addDouble(builder.asInstanceOf[c.Builder[Double]], e.readDouble(in))
      case 5 => c.addBoolean(builder.asInstanceOf[c.Builder[Boolean]], e.readBoolean(in))
      case 7 => c.addChar(builder.asInstanceOf[c.Builder[Char]], e.readChar(in))
      case _ => c.addShort(builder.asInstanceOf[c.Builder[Short]], e.readShort(in))
    }
  }

  protected def writeElements(x: C[Any], size: Int, out: ProtobufWriter): Unit = {
    val e = element
    val d = indexed
    if (d ne null) {
      var i = 0
      (typeTag: @switch) match {
        case 1 =>
          val xs = x.asInstanceOf[C[Int]]
          while (i < size) {
            e.writeInt(d.intAt(xs, i), out)
            i += 1
          }
        case 2 =>
          val xs = x.asInstanceOf[C[Long]]
          while (i < size) {
            e.writeLong(d.longAt(xs, i), out)
            i += 1
          }
        case 3 =>
          val xs = x.asInstanceOf[C[Float]]
          while (i < size) {
            e.writeFloat(d.floatAt(xs, i), out)
            i += 1
          }
        case 4 =>
          val xs = x.asInstanceOf[C[Double]]
          while (i < size) {
            e.writeDouble(d.doubleAt(xs, i), out)
            i += 1
          }
        case 5 =>
          val xs = x.asInstanceOf[C[Boolean]]
          while (i < size) {
            e.writeBoolean(d.booleanAt(xs, i), out)
            i += 1
          }
        case 7 =>
          val xs = x.asInstanceOf[C[Char]]
          while (i < size) {
            e.writeChar(d.charAt(xs, i), out)
            i += 1
          }
        case _ =>
          val xs = x.asInstanceOf[C[Short]]
          while (i < size) {
            e.writeShort(d.shortAt(xs, i), out)
            i += 1
          }
      }
    } else {
      val it = deconstructor.deconstruct(x)
      (typeTag: @switch) match {
        case 1 => while (it.hasNext) e.writeInt(it.next().asInstanceOf[Int], out)
        case 2 => while (it.hasNext) e.writeLong(it.next().asInstanceOf[Long], out)
        case 3 => while (it.hasNext) e.writeFloat(it.next().asInstanceOf[Float], out)
        case 4 => while (it.hasNext) e.writeDouble(it.next().asInstanceOf[Double], out)
        case 5 => while (it.hasNext) e.writeBoolean(it.next().asInstanceOf[Boolean], out)
        case 7 => while (it.hasNext) e.writeChar(it.next().asInstanceOf[Char], out)
        case _ => while (it.hasNext) e.writeShort(it.next().asInstanceOf[Short], out)
      }
    }
  }

  protected def result(builder: Any): C[Any] = constructor.result(builder.asInstanceOf[constructor.Builder[Any]])
}

/**
 * A sequence whose element codec is the predefined `Byte` codec, such as
 * `Array[Byte]`, `Chunk[Byte]` or `List[Byte]`, as the singular scalar `bytes`
 * (4.5), whose zero value is the empty sequence. An `Array`, `IArray`, `Chunk`
 * or `ArraySeq`, known by its standard deconstructor (the schema macro gives
 * arrays constructors of their own), is built from the bytes read without a
 * builder.
 */
private[protobuf] final class BytesCodec[C[_]](
  typeId: TypeId[?],
  constructor: SeqConstructor[C],
  deconstructor: SeqDeconstructor[C]
) extends ScalarCodec[C[Byte]](WireType.LEN, "bytes", typeId, false) {
  private[this] val shape =
    if (deconstructor eq SeqDeconstructor.arrayDeconstructor) 1
    else if (deconstructor eq SeqDeconstructor.iArrayDeconstructor) 2
    else if (deconstructor eq SeqDeconstructor.chunkDeconstructor) 3
    else if (deconstructor eq SeqDeconstructor.arraySeqDeconstructor) 4
    else 0

  def hasZero: Boolean = true

  def isZero(x: C[Byte]): Boolean = deconstructor.size(x) == 0

  val zeroValue: C[Byte] = constructor.empty[Byte]

  def readValue(in: ProtobufReader): C[Byte] = {
    val bytes = in.readBytes()
    ((shape: @switch) match {
      case 1 => bytes
      case 2 => IArray.unsafeFromArray(bytes)
      case 3 => Chunk.fromArray(bytes)
      case 4 => ArraySeq.unsafeWrapArray(bytes)
      case _ =>
        val c       = constructor
        val builder = c.newBuilder[Byte](bytes.length)
        var idx     = 0
        while (idx < bytes.length) {
          c.addByte(builder, bytes(idx))
          idx += 1
        }
        c.result(builder)
    }).asInstanceOf[C[Byte]]
  }

  def writeValue(x: C[Byte], out: ProtobufWriter): Unit = (shape: @switch) match {
    case 1 | 2 =>
      val bytes = x.asInstanceOf[Array[Byte]]
      out.writeVarint32(bytes.length)
      out.writeRaw(bytes)
    case 3 =>
      val bytes = x.asInstanceOf[Chunk[Byte]].toArray
      out.writeVarint32(bytes.length)
      out.writeRaw(bytes)
    case _ =>
      out.writeVarint32(deconstructor.size(x))
      val it = deconstructor.deconstruct(x)
      while (it.hasNext) out.writeByte(it.next().toInt)
  }
}

/**
 * A map as `map<K', V'>` or, when `declared` (the key's Protobuf type is not
 * one of the twelve that proto3 allows as a map key), as `repeated <Map>Entry`
 * (4.6). Each entry is a record whose body `entry` reads and writes. A later
 * entry with an equal key replaces the earlier one. An entry's error gets its
 * index (`.at(i)`), except an error of a value whose key came first, which gets
 * `.atKey(k)` with the key as `keyToDynamic` gives it.
 */
private[protobuf] final class MapCodec[M[_, _]](
  private[protobuf] val typeId: TypeId[?],
  entry: EntryCodec[M],
  declared: Boolean,
  constructor: MapConstructor[M],
  deconstructor: MapDeconstructor[M],
  keyToDynamic: Any => DynamicValue
) extends FieldCodec[M[Any, Any]] {
  private[protobuf] def kind: Int = CodecKind.Map

  private[protobuf] val descriptor: ProtoType =
    if (declared) entry.descriptor
    else entry.valueDescriptor

  private[protobuf] override val fieldLabel: FieldLabel =
    if (declared) FieldLabel.Repeated
    else FieldLabel.Map(entry.keyDescriptor)

  def writeWireType: Int = WireType.LEN

  def accepts(wireType: Int): Boolean = wireType == WireType.LEN

  def writeField(x: M[Any, Any], tagBytes: Array[Byte], out: ProtobufWriter): Unit = {
    val it = deconstructor.deconstruct(x)
    while (it.hasNext) {
      out.writeRaw(tagBytes)
      entry.writeValue(it.next(), out)
    }
  }

  def begin(): AnyRef = new Accumulator(constructor.newObjectBuilder[Any, Any]())

  def accept(state: AnyRef, wireType: Int, in: ProtobufReader): AnyRef = {
    val acc   = state.asInstanceOf[Accumulator]
    val index = acc.count
    val regs  =
      try entry.readValue(in).asInstanceOf[Registers]
      catch {
        case error: EntryValueError =>
          ProtobufCodec.rethrow(new DynamicOptic.Node.AtMapKey(keyToDynamic(error.key)), error.cause)
        case error if NonFatal(error) => ProtobufCodec.rethrow(new DynamicOptic.Node.AtIndex(index), error)
      }
    val c = constructor
    c.addObject(acc.builder.asInstanceOf[c.ObjectBuilder[Any, Any]], entry.key(regs), entry.value(regs))
    acc.count = index + 1
    acc
  }

  def end(state: AnyRef): M[Any, Any] =
    if (state eq null) constructor.emptyObject[Any, Any]
    else {
      val c = constructor
      c.resultObject(state.asInstanceOf[Accumulator].builder.asInstanceOf[c.ObjectBuilder[Any, Any]])
    }
}
