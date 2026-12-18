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
import zio.blocks.schema.{DynamicOptic, SchemaError}
import zio.blocks.schema.SchemaError.ExpectationMismatch
import zio.blocks.schema.codec.BinaryCodec
import zio.blocks.schema.protobuf.internal._
import zio.blocks.typeid.TypeId
import java.nio.ByteBuffer
import scala.util.control.NonFatal

/**
 * Reads and writes values of type `A` as Protocol Buffers (proto3) bytes. Get
 * the codec of a type that has a schema with `Schema#derive(ProtobufFormat)`,
 * or take one of the integer codecs of the companion object. Only this module
 * creates codecs: custom representations go through `Schema#transform` and the
 * derivation overrides of [[ProtobufCodecDeriver]].
 *
 * A record is encoded as a message whose fields are numbered from 1 in
 * declaration order, and a sealed trait with case classes, an `Either` and a
 * `DynamicValue` are messages of their own too ([[ProtobufCodecDeriver]] lists
 * every layout). Any other value, such as an `Int`, is encoded as a message
 * with one field, `value = 1`, so `Schema[Int]` writes the bytes of
 * `google.protobuf.Int32Value`. A message has no terminator, so `decode`
 * consumes its whole input, and an empty input decodes like a message whose
 * fields are all absent: `0` for an `Int`, and a record of absent fields.
 * `protoFile` renders the proto3 `.proto` file that describes these messages,
 * from which `protoc` generates code for other languages.
 *
 * Every `decode` method returns `Left` with one
 * [[zio.blocks.schema.SchemaError]] for the first problem found: an expectation
 * mismatch with a message and the path to the value that failed, such as
 * `Unexpected end of input at: .celsius`. Unknown fields are skipped. The
 * `encode` methods do not validate the value: they throw only what the schema's
 * bindings throw, and, for a `ByteBuffer`, what `ByteBuffer#put` throws.
 *
 * {{{
 * import zio.blocks.schema._
 *
 * case class Reading(sensor: String, celsius: Double)
 * object Reading {
 *   implicit val schema: Schema[Reading] = Schema.derived
 * }
 *
 * val codec: ProtobufCodec[Reading] = Schema[Reading].derive(ProtobufFormat)
 * val bytes = codec.encode(Reading("t1", 21.5))
 *
 * codec.decode(bytes)              // Right(Reading(t1,21.5))
 * codec.decode(bytes.dropRight(1)) // Left(zio.blocks.schema.SchemaError: Unexpected end of input at: .celsius)
 * }}}
 *
 * @see
 *   [[https://zioblocks.com/reference/schema/built-in-codecs/protobuf/ Protobuf]]
 */
abstract class ProtobufCodec[A] private[protobuf] () extends BinaryCodec[A] {

  /**
   * The kind of the codec (`CodecKind`), which decides presence, tags and
   * packing in its parent.
   */
  private[protobuf] def kind: Int

  /** The type the codec reads and writes, which names its definitions. */
  private[protobuf] def typeId: TypeId[?]

  /** The Protobuf type of the codec's values. */
  private[protobuf] def descriptor: ProtoType

  /** The label of a field of this codec. */
  private[protobuf] def fieldLabel: FieldLabel = FieldLabel.Singular

  /** What a field of this codec decodes to when it is absent (`Absent`). */
  private[protobuf] def absentRule: Int

  /**
   * Whether the codec is a message of the generated file, so it is the root
   * message itself.
   */
  private[protobuf] def isRootMessage: Boolean = false

  /**
   * The innermost message codec of a message slot of this codec (9.1), or
   * `null` when a slot of this codec is not a message slot.
   */
  private[protobuf] def mergeTarget: MessageCodec[Any] = null

  /**
   * Decodes the body of a message slot of this codec, the reader's current
   * frame, to the slot's value: the message of `mergeTarget`, then
   * `Some`/`Present` for an optional and the newtypes' `wrap`, each adding its
   * path segment to an error.
   */
  private[protobuf] def readMerged(in: ProtobufReader): Any = mergeTarget.readBody(in)

  /** The message that `decode` and `encode` use at the top level (4.1). */
  private[protobuf] lazy val rootMessage: MessageCodec[A] =
    if (isRootMessage) this.asInstanceOf[MessageCodec[A]]
    else new RootWrapperCodec[A](this)

  /**
   * Decodes a value from all of `input`, or returns `Left` with the first
   * problem found. An empty input gives the value of a message whose fields are
   * all absent.
   *
   * {{{
   * ProtobufCodec.int32Codec.decode(Array[Byte](0x08, 0x05)) // Right(5)
   * ProtobufCodec.int32Codec.decode(Array.emptyByteArray)    // Right(0)
   * ProtobufCodec.int32Codec.decode(Array[Byte](0x08))       // Left(zio.blocks.schema.SchemaError: Unexpected end of input at: .)
   * }}}
   */
  def decode(input: Array[Byte]): Either[SchemaError, A] = {
    var reader = ProtobufCodec.readerPool.get
    if (reader.isInUse) reader = new ProtobufReader
    try {
      reader.reset(input, 0, input.length)
      new Right(rootMessage.readBody(reader))
    } catch {
      case error if NonFatal(error) => new Left(toError(error))
    } finally reader.release()
  }

  /**
   * Decodes a value from the bytes between the buffer's position and its limit.
   * A buffer with an accessible array (`hasArray`) is read in place and keeps
   * its position; any other buffer, such as a direct or read-only one, is
   * copied first, which moves its position to its limit.
   *
   * {{{
   * import java.nio.ByteBuffer
   *
   * val buffer = ByteBuffer.wrap(ProtobufCodec.sint32Codec.encode(-3))
   *
   * ProtobufCodec.sint32Codec.decode(buffer) // Right(-3)
   * buffer.position()                        // 0
   * }}}
   */
  override def decode(input: ByteBuffer): Either[SchemaError, A] = {
    var reader = ProtobufCodec.readerPool.get
    if (reader.isInUse) reader = new ProtobufReader
    try {
      var bytes: Array[Byte] = null
      var offset             = input.position()
      val length             = input.remaining()
      if (input.hasArray) {
        bytes = input.array()
        offset = input.arrayOffset() + offset
      } else {
        bytes = new Array[Byte](length)
        input.get(bytes)
        offset = 0
      }
      reader.reset(bytes, offset, length)
      new Right(rootMessage.readBody(reader))
    } catch {
      case error if NonFatal(error) => new Left(toError(error))
    } finally reader.release()
  }

  /**
   * Encodes `value` into a new byte array that holds exactly its bytes. Fields
   * are written in field-number order, and a field whose value is the proto3
   * default, such as `0` or `""`, is left out.
   *
   * {{{
   * val bytes = ProtobufCodec.int32Codec.encode(150)
   *
   * bytes.map(b => "%02x".format(b & 0xff)).mkString(" ") // 08 96 01
   * ProtobufCodec.int32Codec.encode(0).length              // 0
   * }}}
   */
  def encode(value: A): Array[Byte] = {
    var writer = ProtobufCodec.writerPool.get
    if (writer.isInUse) writer = new ProtobufWriter(new Array[Byte](ProtobufCodec.initialWriterSize))
    writer.reset()
    try {
      rootMessage.writeBody(value, writer)
      writer.toByteArray
    } finally writer.release()
  }

  /**
   * Encodes `value` and puts its bytes into `output` at its position, which
   * moves past them. The value is encoded in full before anything is put, so
   * when `output` has too little room this throws
   * `java.nio.BufferOverflowException` and leaves `output` unchanged; a
   * read-only `output` throws `java.nio.ReadOnlyBufferException`.
   *
   * {{{
   * import java.nio.ByteBuffer
   *
   * val buffer = ByteBuffer.allocate(16)
   * ProtobufCodec.fixed64Codec.encode(42L, buffer)
   *
   * buffer.position() // 9
   * buffer.flip()
   * ProtobufCodec.fixed64Codec.decode(buffer) // Right(42)
   * }}}
   */
  override def encode(value: A, output: ByteBuffer): Unit = {
    var writer = ProtobufCodec.writerPool.get
    if (writer.isInUse) writer = new ProtobufWriter(new Array[Byte](ProtobufCodec.initialWriterSize))
    writer.reset()
    try {
      rootMessage.writeBody(value, writer)
      output.put(writer.toByteArray)
    } finally writer.release()
  }

  /**
   * Renders the proto3 `.proto` file that describes the bytes this codec reads
   * and writes, in the package `packageName`, or with no `package` line for
   * `""`. The first message is the one that `encode` writes, and every message
   * and enum it reaches follows at the top level of the file, in the order the
   * fields first refer to them. The file imports exactly the well-known types
   * it uses (`google.protobuf.Timestamp`, `Duration` and `Empty`) and names
   * them with a leading dot. The same codec always renders the same text, and
   * `protoc` compiles it without errors or warnings.
   *
   * Fields keep their numbers and declaration order, with names in
   * `snake_case`, and enum values take their enum's name as a prefix, as in
   * `TIER_FREE = 0`. A name that would clash in protoc gets a suffix: `2`, `3`,
   * ... after the name of a message or an enum, and `_2`, `_3`, ... after the
   * name of a field or an enum value. A type is written once when all its uses
   * have the same bytes. When an override changes the encoding inside one use,
   * such as `$(_.customer.billing.zip)`, the uses get messages of their own,
   * named like other clashes (`Customer` and `Customer2`).
   *
   * {{{
   * import zio.blocks.schema._
   *
   * case class Parcel(id: Long, tags: List[String], shippedAt: java.time.Instant)
   * object Parcel {
   *   implicit val schema: Schema[Parcel] = Schema.derived
   * }
   *
   * println(Schema[Parcel].derive(ProtobufFormat).protoFile("shipping.v1"))
   * // syntax = "proto3";
   * //
   * // package shipping.v1;
   * //
   * // import "google/protobuf/timestamp.proto";
   * //
   * // message Parcel {
   * //   int64 id = 1;
   * //   repeated string tags = 2;
   * //   .google.protobuf.Timestamp shipped_at = 3;
   * // }
   * }}}
   *
   * @throws java.lang.IllegalArgumentException
   *   when `packageName` is not identifiers (`[A-Za-z_][A-Za-z0-9_]*`)
   *   separated by dots, or is `google.protobuf` or a package inside it, which
   *   belong to Google's well-known types
   */
  def protoFile(packageName: String): String = ProtoRenderer.render(rootMessage.messageDef, packageName)

  private[this] def toError(error: Throwable): SchemaError = new SchemaError(
    new ::(
      ExpectationMismatch(
        error match {
          case e: ProtobufCodecError =>
            var list  = e.spans
            val array = new Array[DynamicOptic.Node](list.size)
            var idx   = 0
            while (list ne Nil) {
              array(idx) = list.head
              idx += 1
              list = list.tail
            }
            new DynamicOptic(Chunk.fromArray(array))
          case _ => DynamicOptic.root
        },
        ProtobufCodec.messageOf(error)
      ),
      Nil
    )
  )
}

/**
 * The integer codecs of the ten Protobuf integer encodings. `int32Codec` and
 * `int64Codec` are what [[ProtobufCodecDeriver]] uses for `Int` and `Long`, so
 * `Schema[Int].derive(ProtobufFormat)` returns `int32Codec` itself. To use
 * another encoding, override the instance at derivation, by type
 * (`ProtobufCodecDeriver.withInstance[Long](ProtobufCodec.sint64Codec)`), by
 * optic (`DerivationBuilder#instance`) or by parent type and field name. The
 * unsigned and fixed encodings map an `Int` or `Long` to the field's 32 or 64
 * bits, as protobuf-java does, so `uint32Codec` writes `-1` as 4294967295.
 *
 * The `decode` and `encode` methods of every codec reuse one reader and one
 * writer per thread, and create a new one when a call on the same thread is
 * already using them.
 */
object ProtobufCodec {
  private[protobuf] final val initialWriterSize = 32768

  private val readerPool: ThreadLocal[ProtobufReader] = new ThreadLocal[ProtobufReader] {
    override def initialValue(): ProtobufReader = new ProtobufReader
  }

  private val writerPool: ThreadLocal[ProtobufWriter] = new ThreadLocal[ProtobufWriter] {
    override def initialValue(): ProtobufWriter = new ProtobufWriter(new Array[Byte](initialWriterSize))
  }

  /**
   * An `Int` as `int32`, the default: a varint of 1 to 5 bytes for a
   * non-negative value and 10 bytes for a negative one, as protobuf-java writes
   * it.
   *
   * {{{
   * ProtobufCodec.int32Codec.encode(-1).length // 11
   * }}}
   */
  val int32Codec: ProtobufCodec[Int] = ScalarCodecs.int32

  /**
   * An `Int` as `sint32`: a ZigZag varint, so small negative values are short
   * (`-1` is one byte, `01`).
   *
   * {{{
   * ProtobufCodec.sint32Codec.encode(-1).length // 2
   * }}}
   */
  val sint32Codec: ProtobufCodec[Int] = ScalarCodecs.sint32

  /**
   * An `Int` as `uint32`: a varint of the value's 32 bits read as unsigned, so
   * a negative `Int` stands for a value from 2^31 to 2^32 - 1 and takes 5
   * bytes.
   */
  val uint32Codec: ProtobufCodec[Int] = ScalarCodecs.uint32

  /**
   * An `Int` as `fixed32`: its 32 bits, little-endian, read as unsigned by
   * other languages.
   */
  val fixed32Codec: ProtobufCodec[Int] = ScalarCodecs.fixed32

  /** An `Int` as `sfixed32`: its 32 bits, little-endian, read as signed. */
  val sfixed32Codec: ProtobufCodec[Int] = ScalarCodecs.sfixed32

  /**
   * A `Long` as `int64`, the default: a varint of 1 to 10 bytes, 10 for a
   * negative value.
   */
  val int64Codec: ProtobufCodec[Long] = ScalarCodecs.int64

  /**
   * A `Long` as `sint64`: a ZigZag varint, so small negative values are short.
   */
  val sint64Codec: ProtobufCodec[Long] = ScalarCodecs.sint64

  /** A `Long` as `uint64`: a varint of the value's 64 bits read as unsigned. */
  val uint64Codec: ProtobufCodec[Long] = ScalarCodecs.uint64

  /**
   * A `Long` as `fixed64`: its 64 bits, little-endian, read as unsigned by
   * other languages.
   */
  val fixed64Codec: ProtobufCodec[Long] = ScalarCodecs.fixed64

  /** A `Long` as `sfixed64`: its 64 bits, little-endian, read as signed. */
  val sfixed64Codec: ProtobufCodec[Long] = ScalarCodecs.sfixed64

  /** Rethrows `error` with `span` in front of its path. */
  private[protobuf] def rethrow(span: DynamicOptic.Node, error: Throwable): Nothing = error match {
    case e: ProtobufCodecError => throw e.copy(spans = span :: e.spans)
    case _                     => throw new ProtobufCodecError(span :: Nil, messageOf(error))
  }

  /**
   * The message of `error`, or `<class>: (no message)` when it has none (10.1).
   */
  private[protobuf] def messageOf(error: Throwable): String = {
    val message = error.getMessage
    if (message eq null) s"${error.getClass.getName}: (no message)"
    else message
  }
}

/**
 * The exception that the reader and the codecs throw while decoding, without a
 * stack trace; `decode` turns it into a `SchemaError` whose path is `spans`.
 */
private[protobuf] case class ProtobufCodecError(spans: List[DynamicOptic.Node], message: String)
    extends Throwable(message, null, false, false)
