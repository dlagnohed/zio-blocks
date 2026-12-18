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

import zio.blocks.schema.json.Json
import zio.blocks.schema.protobuf.ProtobufCodec
import zio.blocks.typeid.TypeId
import java.time._
import java.util.{Currency, UUID}

/**
 * The kind of a codec, which decides presence, tags and packing in its parent.
 */
private[protobuf] object CodecKind {
  final val Scalar   = 0
  final val Enum     = 1
  final val Message  = 2
  final val Optional = 3
  final val Repeated = 4
  final val Map      = 5
}

/** What a message field decodes to when it is absent (7.2). */
private[protobuf] object Absent {

  /**
   * The proto3 zero value of a scalar or enum; the Scala default is ignored.
   */
  final val Zero = 0

  /** The Scala default, or else the message decoded from zero bytes. */
  final val Message = 1

  /** The Scala default, or else `Missing field number N`. */
  final val Missing = 2

  /**
   * The non-singular codec's `end(null)`: `None`, an empty collection or map.
   */
  final val End = 3
}

/**
 * A codec of a value that is one field record on the wire: a scalar, an enum or
 * a message. `writeValue` and `readValue` write and read the value after its
 * tag; a LEN codec includes the length. The unboxed `read*`, `write*` and
 * `isZero*` methods move a value of each primitive register type without
 * boxing; the defaults box, and the primitive codecs override them.
 */
private[protobuf] abstract class SingularCodec[A] extends ProtobufCodec[A] {
  def wireType: Int

  def writeValue(x: A, out: ProtobufWriter): Unit

  def readValue(in: ProtobufReader): A

  /** Whether the type has a value that corresponds to the proto3 default. */
  def hasZero: Boolean

  /** Whether `x` is the proto3 default, which implicit presence omits. */
  def isZero(x: A): Boolean

  /** The proto3 default value, when `hasZero`. */
  def zeroValue: A

  /** Whether a repeated field of this codec is packed. */
  def packable: Boolean

  private[protobuf] def absentRule: Int = if (hasZero) Absent.Zero else Absent.Missing

  def readInt(in: ProtobufReader): Int = readValue(in).asInstanceOf[Int]

  def readLong(in: ProtobufReader): Long = readValue(in).asInstanceOf[Long]

  def readFloat(in: ProtobufReader): Float = readValue(in).asInstanceOf[Float]

  def readDouble(in: ProtobufReader): Double = readValue(in).asInstanceOf[Double]

  def readBoolean(in: ProtobufReader): Boolean = readValue(in).asInstanceOf[Boolean]

  def readByte(in: ProtobufReader): Byte = readValue(in).asInstanceOf[Byte]

  def readChar(in: ProtobufReader): Char = readValue(in).asInstanceOf[Char]

  def readShort(in: ProtobufReader): Short = readValue(in).asInstanceOf[Short]

  def writeInt(x: Int, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def writeLong(x: Long, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def writeFloat(x: Float, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def writeDouble(x: Double, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def writeBoolean(x: Boolean, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def writeByte(x: Byte, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def writeChar(x: Char, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def writeShort(x: Short, out: ProtobufWriter): Unit = writeValue(x.asInstanceOf[A], out)

  def isZeroInt(x: Int): Boolean = isZero(x.asInstanceOf[A])

  def isZeroLong(x: Long): Boolean = isZero(x.asInstanceOf[A])

  def isZeroFloat(x: Float): Boolean = isZero(x.asInstanceOf[A])

  def isZeroDouble(x: Double): Boolean = isZero(x.asInstanceOf[A])

  def isZeroBoolean(x: Boolean): Boolean = isZero(x.asInstanceOf[A])

  def isZeroByte(x: Byte): Boolean = isZero(x.asInstanceOf[A])

  def isZeroChar(x: Char): Boolean = isZero(x.asInstanceOf[A])

  def isZeroShort(x: Short): Boolean = isZero(x.asInstanceOf[A])
}

/**
 * A scalar codec: its kind is `Scalar` and its descriptor a `ProtoType.Scalar`.
 */
private[protobuf] abstract class ScalarCodec[A](
  final val wireType: Int,
  scalarName: String,
  private[protobuf] val typeId: TypeId[?],
  final val packable: Boolean
) extends SingularCodec[A] {
  private[protobuf] val descriptor: ProtoType = ProtoType.Scalar(scalarName)

  private[protobuf] def kind: Int = CodecKind.Scalar
}

/** An `Int` codec of one of the five 32-bit encodings. */
private[protobuf] sealed abstract class IntScalarCodec(wireType: Int, scalarName: String)
    extends ScalarCodec[Int](wireType, scalarName, TypeId.int, true) {
  final def hasZero: Boolean = true

  final def isZero(x: Int): Boolean = x == 0

  final val zeroValue: Int = 0

  final override def isZeroInt(x: Int): Boolean = x == 0

  final def readValue(in: ProtobufReader): Int = readInt(in)

  final def writeValue(x: Int, out: ProtobufWriter): Unit = writeInt(x, out)
}

/** A `Long` codec of one of the five 64-bit encodings. */
private[protobuf] sealed abstract class LongScalarCodec(wireType: Int, scalarName: String)
    extends ScalarCodec[Long](wireType, scalarName, TypeId.long, true) {
  final def hasZero: Boolean = true

  final def isZero(x: Long): Boolean = x == 0L

  final val zeroValue: Long = 0L

  final override def isZeroLong(x: Long): Boolean = x == 0L

  final def readValue(in: ProtobufReader): Long = readLong(in)

  final def writeValue(x: Long, out: ProtobufWriter): Unit = writeLong(x, out)
}

/**
 * A codec that writes its values as an `int32` varint, such as `DayOfWeek`.
 * `zero` is the value that corresponds to the proto3 default, or `null` when
 * the type has none.
 */
private[protobuf] final class IntEncodedCodec[A <: AnyRef](
  typeId: TypeId[A],
  zero: A,
  toInt: A => Int,
  fromInt: Int => A
) extends ScalarCodec[A](WireType.VARINT, "int32", typeId, true) {
  def hasZero: Boolean = zero ne null

  def isZero(x: A): Boolean = (zero ne null) && toInt(x) == 0

  def zeroValue: A = zero

  def readValue(in: ProtobufReader): A = fromInt(in.readVarint32())

  def writeValue(x: A, out: ProtobufWriter): Unit = out.writeInt32(toInt(x))
}

/**
 * A codec that writes its values as a `string` with no zero value, such as
 * `UUID` or `LocalDate`.
 */
private[protobuf] final class StringEncodedCodec[A](typeId: TypeId[A], encode: A => String, decode: String => A)
    extends ScalarCodec[A](WireType.LEN, "string", typeId, false) {
  def hasZero: Boolean = false

  def isZero(x: A): Boolean = false

  def zeroValue: A = null.asInstanceOf[A]

  def readValue(in: ProtobufReader): A = decode(in.readString())

  def writeValue(x: A, out: ProtobufWriter): Unit = out.writeString(encode(x))
}

/** The scalar codecs of table 4.2 and the ten integer encodings. */
private[protobuf] object ScalarCodecs {
  import WireType._

  val int32: IntScalarCodec = new IntScalarCodec(VARINT, "int32") {
    override def readInt(in: ProtobufReader): Int = in.readVarint32()

    override def writeInt(x: Int, out: ProtobufWriter): Unit = out.writeInt32(x)
  }

  val sint32: IntScalarCodec = new IntScalarCodec(VARINT, "sint32") {
    override def readInt(in: ProtobufReader): Int = in.readSInt32()

    override def writeInt(x: Int, out: ProtobufWriter): Unit = out.writeSInt32(x)
  }

  val uint32: IntScalarCodec = new IntScalarCodec(VARINT, "uint32") {
    override def readInt(in: ProtobufReader): Int = in.readVarint32()

    override def writeInt(x: Int, out: ProtobufWriter): Unit = out.writeVarint32(x)
  }

  val fixed32: IntScalarCodec = new IntScalarCodec(I32, "fixed32") {
    override def readInt(in: ProtobufReader): Int = in.readFixed32()

    override def writeInt(x: Int, out: ProtobufWriter): Unit = out.writeFixed32(x)
  }

  val sfixed32: IntScalarCodec = new IntScalarCodec(I32, "sfixed32") {
    override def readInt(in: ProtobufReader): Int = in.readFixed32()

    override def writeInt(x: Int, out: ProtobufWriter): Unit = out.writeFixed32(x)
  }

  val int64: LongScalarCodec = new LongScalarCodec(VARINT, "int64") {
    override def readLong(in: ProtobufReader): Long = in.readVarint64()

    override def writeLong(x: Long, out: ProtobufWriter): Unit = out.writeVarint64(x)
  }

  val sint64: LongScalarCodec = new LongScalarCodec(VARINT, "sint64") {
    override def readLong(in: ProtobufReader): Long = in.readSInt64()

    override def writeLong(x: Long, out: ProtobufWriter): Unit = out.writeSInt64(x)
  }

  val uint64: LongScalarCodec = new LongScalarCodec(VARINT, "uint64") {
    override def readLong(in: ProtobufReader): Long = in.readVarint64()

    override def writeLong(x: Long, out: ProtobufWriter): Unit = out.writeVarint64(x)
  }

  val fixed64: LongScalarCodec = new LongScalarCodec(I64, "fixed64") {
    override def readLong(in: ProtobufReader): Long = in.readFixed64()

    override def writeLong(x: Long, out: ProtobufWriter): Unit = out.writeFixed64(x)
  }

  val sfixed64: LongScalarCodec = new LongScalarCodec(I64, "sfixed64") {
    override def readLong(in: ProtobufReader): Long = in.readFixed64()

    override def writeLong(x: Long, out: ProtobufWriter): Unit = out.writeFixed64(x)
  }

  val boolean: ScalarCodec[Boolean] = new ScalarCodec[Boolean](VARINT, "bool", TypeId.boolean, true) {
    def hasZero: Boolean = true

    def isZero(x: Boolean): Boolean = !x

    val zeroValue: Boolean = false

    def readValue(in: ProtobufReader): Boolean = in.readBoolean()

    def writeValue(x: Boolean, out: ProtobufWriter): Unit = out.writeBoolean(x)

    override def readBoolean(in: ProtobufReader): Boolean = in.readBoolean()

    override def writeBoolean(x: Boolean, out: ProtobufWriter): Unit = out.writeBoolean(x)

    override def isZeroBoolean(x: Boolean): Boolean = !x
  }

  val byte: ScalarCodec[Byte] = new ScalarCodec[Byte](VARINT, "int32", TypeId.byte, true) {
    def hasZero: Boolean = true

    def isZero(x: Byte): Boolean = x == 0

    val zeroValue: Byte = 0

    def readValue(in: ProtobufReader): Byte = readByte(in)

    def writeValue(x: Byte, out: ProtobufWriter): Unit = out.writeInt32(x.toInt)

    override def readByte(in: ProtobufReader): Byte = {
      val v = in.readVarint32()
      if (v < Byte.MinValue || v > Byte.MaxValue) ProtobufReader.error(s"Expected a value from -128 to 127, got $v")
      v.toByte
    }

    override def writeByte(x: Byte, out: ProtobufWriter): Unit = out.writeInt32(x.toInt)

    override def isZeroByte(x: Byte): Boolean = x == 0
  }

  val short: ScalarCodec[Short] = new ScalarCodec[Short](VARINT, "int32", TypeId.short, true) {
    def hasZero: Boolean = true

    def isZero(x: Short): Boolean = x == 0

    val zeroValue: Short = 0

    def readValue(in: ProtobufReader): Short = readShort(in)

    def writeValue(x: Short, out: ProtobufWriter): Unit = out.writeInt32(x.toInt)

    override def readShort(in: ProtobufReader): Short = {
      val v = in.readVarint32()
      if (v < Short.MinValue || v > Short.MaxValue) {
        ProtobufReader.error(s"Expected a value from -32768 to 32767, got $v")
      }
      v.toShort
    }

    override def writeShort(x: Short, out: ProtobufWriter): Unit = out.writeInt32(x.toInt)

    override def isZeroShort(x: Short): Boolean = x == 0
  }

  val char: ScalarCodec[Char] = new ScalarCodec[Char](VARINT, "uint32", TypeId.char, true) {
    def hasZero: Boolean = true

    def isZero(x: Char): Boolean = x == '\u0000'

    val zeroValue: Char = '\u0000'

    def readValue(in: ProtobufReader): Char = readChar(in)

    def writeValue(x: Char, out: ProtobufWriter): Unit = out.writeVarint32(x.toInt)

    override def readChar(in: ProtobufReader): Char = {
      val v = in.readVarint32()
      if ((v & 0xffffffffL) > 0xffffL) {
        ProtobufReader.error(s"Expected a char code from 0 to 65535, got ${WireType.unsigned(v)}")
      }
      v.toChar
    }

    override def writeChar(x: Char, out: ProtobufWriter): Unit = out.writeVarint32(x.toInt)

    override def isZeroChar(x: Char): Boolean = x == '\u0000'
  }

  val float: ScalarCodec[Float] = new ScalarCodec[Float](I32, "float", TypeId.float, true) {
    def hasZero: Boolean = true

    def isZero(x: Float): Boolean = java.lang.Float.floatToRawIntBits(x) == 0

    val zeroValue: Float = 0.0f

    def readValue(in: ProtobufReader): Float = in.readFloat()

    def writeValue(x: Float, out: ProtobufWriter): Unit = out.writeFloat(x)

    override def readFloat(in: ProtobufReader): Float = in.readFloat()

    override def writeFloat(x: Float, out: ProtobufWriter): Unit = out.writeFloat(x)

    override def isZeroFloat(x: Float): Boolean = java.lang.Float.floatToRawIntBits(x) == 0
  }

  val double: ScalarCodec[Double] = new ScalarCodec[Double](I64, "double", TypeId.double, true) {
    def hasZero: Boolean = true

    def isZero(x: Double): Boolean = java.lang.Double.doubleToRawLongBits(x) == 0L

    val zeroValue: Double = 0.0

    def readValue(in: ProtobufReader): Double = in.readDouble()

    def writeValue(x: Double, out: ProtobufWriter): Unit = out.writeDouble(x)

    override def readDouble(in: ProtobufReader): Double = in.readDouble()

    override def writeDouble(x: Double, out: ProtobufWriter): Unit = out.writeDouble(x)

    override def isZeroDouble(x: Double): Boolean = java.lang.Double.doubleToRawLongBits(x) == 0L
  }

  val string: ScalarCodec[String] = new ScalarCodec[String](LEN, "string", TypeId.string, false) {
    def hasZero: Boolean = true

    def isZero(x: String): Boolean = x.isEmpty

    val zeroValue: String = ""

    def readValue(in: ProtobufReader): String = in.readString()

    def writeValue(x: String, out: ProtobufWriter): Unit = out.writeString(x)
  }

  val bigInt: StringEncodedCodec[BigInt] = new StringEncodedCodec[BigInt](
    TypeId.bigInt,
    _.toString,
    s => {
      val digits = countDigits(s, s.length)
      if (digits > MaxBigDigits)
        ProtobufReader.error(s"Expected a BigInt with at most $MaxBigDigits digits, got $digits")
      BigInt(s)
    }
  )

  val bigDecimal: StringEncodedCodec[BigDecimal] = new StringEncodedCodec[BigDecimal](
    TypeId.bigDecimal,
    _.underlying.toString,
    s => {
      checkBigDecimal(s)
      BigDecimal(s)
    }
  )

  val dayOfWeek: IntEncodedCodec[DayOfWeek] =
    new IntEncodedCodec[DayOfWeek](TypeId.dayOfWeek, null, _.getValue, DayOfWeek.of)

  val month: IntEncodedCodec[Month] = new IntEncodedCodec[Month](TypeId.month, null, _.getValue, Month.of)

  val year: IntEncodedCodec[Year] = new IntEncodedCodec[Year](TypeId.year, Year.of(0), _.getValue, Year.of)

  val zoneOffset: IntEncodedCodec[ZoneOffset] =
    new IntEncodedCodec[ZoneOffset](TypeId.zoneOffset, ZoneOffset.UTC, _.getTotalSeconds, ZoneOffset.ofTotalSeconds)

  val localDate: StringEncodedCodec[LocalDate] = new StringEncodedCodec[LocalDate](
    TypeId.localDate,
    Json.localDateRawCodec.encodeToString(_),
    Json.localDateRawCodec.decodeUnsafe(_)
  )

  val localDateTime: StringEncodedCodec[LocalDateTime] = new StringEncodedCodec[LocalDateTime](
    TypeId.localDateTime,
    Json.localDateTimeRawCodec.encodeToString(_),
    Json.localDateTimeRawCodec.decodeUnsafe(_)
  )

  val localTime: StringEncodedCodec[LocalTime] = new StringEncodedCodec[LocalTime](
    TypeId.localTime,
    Json.localTimeRawCodec.encodeToString(_),
    Json.localTimeRawCodec.decodeUnsafe(_)
  )

  val offsetDateTime: StringEncodedCodec[OffsetDateTime] = new StringEncodedCodec[OffsetDateTime](
    TypeId.offsetDateTime,
    Json.offsetDateTimeRawCodec.encodeToString(_),
    Json.offsetDateTimeRawCodec.decodeUnsafe(_)
  )

  val offsetTime: StringEncodedCodec[OffsetTime] = new StringEncodedCodec[OffsetTime](
    TypeId.offsetTime,
    Json.offsetTimeRawCodec.encodeToString(_),
    Json.offsetTimeRawCodec.decodeUnsafe(_)
  )

  val zonedDateTime: StringEncodedCodec[ZonedDateTime] = new StringEncodedCodec[ZonedDateTime](
    TypeId.zonedDateTime,
    Json.zonedDateTimeRawCodec.encodeToString(_),
    Json.zonedDateTimeRawCodec.decodeUnsafe(_)
  )

  val monthDay: StringEncodedCodec[MonthDay] = new StringEncodedCodec[MonthDay](
    TypeId.monthDay,
    Json.monthDayRawCodec.encodeToString(_),
    Json.monthDayRawCodec.decodeUnsafe(_)
  )

  val period: StringEncodedCodec[Period] = new StringEncodedCodec[Period](
    TypeId.period,
    Json.periodRawCodec.encodeToString(_),
    Json.periodRawCodec.decodeUnsafe(_)
  )

  val yearMonth: StringEncodedCodec[YearMonth] =
    new StringEncodedCodec[YearMonth](TypeId.yearMonth, _.toString, YearMonth.parse(_))

  val zoneId: StringEncodedCodec[ZoneId] = new StringEncodedCodec[ZoneId](TypeId.zoneId, _.getId, ZoneId.of(_))

  val currency: StringEncodedCodec[Currency] =
    new StringEncodedCodec[Currency](TypeId.currency, _.getCurrencyCode, Currency.getInstance(_))

  val uuid: StringEncodedCodec[UUID] = new StringEncodedCodec[UUID](TypeId.uuid, _.toString, UUID.fromString(_))

  /**
   * The number of decimal digits in the first `end` characters of `s`. A digit
   * is every character that `Character.isDigit` accepts, such as U+FF19
   * FULLWIDTH DIGIT NINE, because `java.math.BigInteger` parses all of them.
   */
  private[this] def countDigits(s: String, end: Int): Int = {
    var digits = 0
    var idx    = 0
    while (idx < end) {
      if (Character.isDigit(s.charAt(idx))) digits += 1
      idx += 1
    }
    digits
  }

  /**
   * Fails unless `s` has at most 307 mantissa digits and its scale (the
   * fraction digits minus the exponent) is from -6177 to 6177. Digits are
   * counted and the exponent is read as `java.math.BigDecimal` parses them, so
   * every character that `Character.isDigit` accepts is a digit.
   */
  private[this] def checkBigDecimal(s: String): Unit = {
    val len        = s.length
    var idx        = 0
    var digits     = 0
    var fraction   = 0
    var inFraction = false
    while (idx < len && s.charAt(idx) != 'e' && s.charAt(idx) != 'E') {
      val c = s.charAt(idx)
      if (Character.isDigit(c)) {
        digits += 1
        if (inFraction) fraction += 1
      } else if (c == '.') inFraction = true
      idx += 1
    }
    var exponent = 0L
    if (idx < len) {
      idx += 1
      var negative = false
      if (idx < len && (s.charAt(idx) == '+' || s.charAt(idx) == '-')) {
        negative = s.charAt(idx) == '-'
        idx += 1
      }
      while (idx < len) {
        val digit = Character.digit(s.charAt(idx), 10)
        if (digit >= 0 && exponent < 100000000000L) exponent = exponent * 10 + digit
        idx += 1
      }
      if (negative) exponent = -exponent
    }
    val scale = fraction - exponent
    if (digits > MaxBigDigits || scale > MaxBigDecimalScale || scale < -MaxBigDecimalScale) {
      ProtobufReader.error(
        s"Expected a BigDecimal with at most $MaxBigDigits digits and a scale from -$MaxBigDecimalScale to $MaxBigDecimalScale"
      )
    }
  }
}
