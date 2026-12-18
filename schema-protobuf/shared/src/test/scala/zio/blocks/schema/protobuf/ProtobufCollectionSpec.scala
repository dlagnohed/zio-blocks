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
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.schema.protobuf.internal._
import zio.blocks.typeid.TypeId
import zio.test._
import java.nio.charset.StandardCharsets.UTF_8
import java.time.{DayOfWeek, Instant}
import java.util.UUID
import scala.collection.immutable.ArraySeq

object ProtobufCollectionSpec extends SchemaBaseSpec {
  case class Point(x: Int, y: Int)
  object Point {
    implicit val schema: Schema[Point] = Schema.derived
  }

  enum Color derives Schema {
    case Red, Green, Blue
  }

  case class Lists(
    bools: List[Boolean],
    shorts: List[Short],
    chars: List[Char],
    ints: List[Int],
    longs: List[Long],
    floats: List[Float],
    doubles: List[Double]
  )
  object Lists {
    implicit val schema: Schema[Lists] = Schema.derived
  }

  case class Arrays(
    bools: Array[Boolean],
    shorts: Array[Short],
    chars: Array[Char],
    ints: Array[Int],
    longs: Array[Long],
    floats: Array[Float],
    doubles: Array[Double]
  )
  object Arrays {
    implicit val schema: Schema[Arrays] = Schema.derived
  }

  case class Collections(
    list: List[Int],
    vector: Vector[Int],
    set: Set[Int],
    array: Array[Int],
    arraySeq: ArraySeq[Int],
    chunk: Chunk[Int],
    iArray: IArray[Int],
    seq: Seq[Int],
    indexedSeq: IndexedSeq[Int]
  )
  object Collections {
    implicit val schema: Schema[Collections] = Schema.derived
  }

  case class Strings(
    list: List[String],
    vector: Vector[String],
    set: Set[String],
    array: Array[String],
    chunk: Chunk[String]
  )
  object Strings {
    implicit val schema: Schema[Strings] = Schema.derived
  }

  case class Points(points: List[Point])
  object Points {
    implicit val schema: Schema[Points] = Schema.derived
  }

  case class Palette(colors: List[Color])
  object Palette {
    implicit val schema: Schema[Palette] = Schema.derived
  }

  case class Fixed(ints: List[Int], longs: List[Long])
  object Fixed extends CompanionOptics[Fixed] {
    implicit val schema: Schema[Fixed] = Schema.derived

    val ints: Traversal[Fixed, Int]   = $(_.ints.each)
    val longs: Traversal[Fixed, Long] = $(_.longs.each)
  }

  case class SmallBytes(xs: List[Byte])
  object SmallBytes {
    implicit val schema: Schema[SmallBytes] = {
      implicit val byteAsInt: Schema[Byte] = Schema[Int].transform[Byte](_.toByte, _.toInt)(using TypeId.byte)
      Schema.derived
    }
  }

  case class Blobs(
    array: Array[Byte],
    chunk: Chunk[Byte],
    iArray: IArray[Byte],
    arraySeq: ArraySeq[Byte],
    list: List[Byte],
    vector: Vector[Byte],
    set: Set[Byte]
  )
  object Blobs {
    implicit val schema: Schema[Blobs] = Schema.derived
  }

  case class BlobList(blobs: List[Array[Byte]])
  object BlobList {
    implicit val schema: Schema[BlobList] = Schema.derived
  }

  case class ScalarKeys(
    strings: Map[String, Int],
    ints: Map[Int, String],
    longs: Map[Long, Double],
    bools: Map[Boolean, Int],
    chars: Map[Char, Int],
    uuids: Map[UUID, Int],
    days: Map[DayOfWeek, Long]
  )
  object ScalarKeys {
    implicit val schema: Schema[ScalarKeys] = Schema.derived
  }

  case class DeclaredKeys(
    doubles: Map[Double, String],
    floats: Map[Float, Int],
    bytes: Map[Chunk[Byte], Int],
    colors: Map[Color, Int],
    points: Map[Point, Int],
    instants: Map[Instant, Int],
    options: Map[Option[Int], String]
  )
  object DeclaredKeys {
    implicit val schema: Schema[DeclaredKeys] = Schema.derived
  }

  case class Scores(m: Map[String, Int])
  object Scores {
    implicit val schema: Schema[Scores] = Schema.derived
  }

  case class SmallMaps(bytes: Map[Byte, Short], units: Map[String, Unit])
  object SmallMaps {
    implicit val schema: Schema[SmallMaps] = Schema.derived
  }

  case class Wrapped(
    optOpt: Option[Option[Int]],
    optList: Option[List[Int]],
    listOpt: List[Option[Int]],
    listList: List[List[Int]],
    listMap: List[Map[String, Int]],
    mapList: Map[String, List[Int]],
    either: Either[Option[Int], String]
  )
  object Wrapped {
    implicit val schema: Schema[Wrapped] = Schema.derived
  }

  case class IntCollections(xs: List[Int], m: Map[Int, Int])
  object IntCollections extends CompanionOptics[IntCollections] {
    implicit val schema: Schema[IntCollections] = Schema.derived

    val each: Traversal[IntCollections, Int]   = $(_.xs.each)
    val keys: Traversal[IntCollections, Int]   = $(_.m.eachKey)
    val values: Traversal[IntCollections, Int] = $(_.m.eachValue)
  }

  case class LongCollections(xs: List[Long], m: Map[Long, Long])
  object LongCollections extends CompanionOptics[LongCollections] {
    implicit val schema: Schema[LongCollections] = Schema.derived

    val each: Traversal[LongCollections, Long]   = $(_.xs.each)
    val keys: Traversal[LongCollections, Long]   = $(_.m.eachKey)
    val values: Traversal[LongCollections, Long] = $(_.m.eachValue)
  }

  private[this] val listsHex =
    "0a 02 01 00 12 0c ff ff ff ff ff ff ff ff ff 01 ac 02 1a 04 61 ff ff 03 22 0b 00 ff ff ff ff ff ff ff ff ff 01 " +
      "2a 0b 01 80 80 80 80 80 80 80 80 80 01 32 04 00 00 c0 3f 3a 08 00 00 00 00 00 00 00 80"

  private[this] val noLists = Lists(Nil, Nil, Nil, Nil, Nil, Nil, Nil)

  private[this] def messageOf(codec: ProtobufCodec[?]): MessageDef = codec.descriptor match {
    case ProtoType.MessageRef(definition) => definition
    case other                            => throw new AssertionError(s"not a message: $other")
  }

  private[this] def fieldsOf(codec: ProtobufCodec[?]): IndexedSeq[FieldDef] = messageOf(codec).fields

  private[this] def messageIn(tpe: ProtoType): MessageDef = tpe match {
    case ProtoType.MessageRef(definition) => definition
    case other                            => throw new AssertionError(s"not a message: $other")
  }

  /**
   * `tag`, the length of `body` and `body`, for a body of fewer than 128 bytes.
   */
  private[this] def lengthDelimited(tag: String, body: String): String =
    f"$tag ${fromHex(body).length}%02x $body".trim

  private[this] def string(tag: String, s: String): String = lengthDelimited(tag, toHex(s.getBytes(UTF_8)))

  private[this] val intEncodings: List[(String, ProtobufCodec[Int], Boolean, String, String)] = List(
    ("int32", ProtobufCodec.int32Codec, false, "ff ff ff ff ff ff ff ff ff 01", "01"),
    ("sint32", ProtobufCodec.sint32Codec, false, "01", "02"),
    ("uint32", ProtobufCodec.uint32Codec, false, "ff ff ff ff 0f", "01"),
    ("fixed32", ProtobufCodec.fixed32Codec, true, "ff ff ff ff", "01 00 00 00"),
    ("sfixed32", ProtobufCodec.sfixed32Codec, true, "ff ff ff ff", "01 00 00 00")
  )

  private[this] val longEncodings: List[(String, ProtobufCodec[Long], Boolean, String, String)] = List(
    ("int64", ProtobufCodec.int64Codec, false, "ff ff ff ff ff ff ff ff ff 01", "01"),
    ("sint64", ProtobufCodec.sint64Codec, false, "01", "02"),
    ("uint64", ProtobufCodec.uint64Codec, false, "ff ff ff ff ff ff ff ff ff 01", "01"),
    ("fixed64", ProtobufCodec.fixed64Codec, true, "ff ff ff ff ff ff ff ff", "01 00 00 00 00 00 00 00"),
    ("sfixed64", ProtobufCodec.sfixed64Codec, true, "ff ff ff ff ff ff ff ff", "01 00 00 00 00 00 00 00")
  )

  /**
   * The bytes of `xs = List(-1, 1)` and `m = Map(-1 -> 1)` when every element,
   * key and value is written with an encoding whose values -1 and 1 have the
   * bytes `minusOne` and `one`, with `keyTag` and `valueTag` in the entry.
   */
  private[this] def overriddenHex(minusOne: String, one: String, keyTag: String, valueTag: String): String =
    lengthDelimited("0a", s"$minusOne $one") + " " + lengthDelimited("12", s"$keyTag $minusOne $valueTag $one")

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufCollectionSpec")(
    suite("repeated fields")(
      test("lists of every primitive are packed, through the specialized codecs") {
        roundTrip(
          Lists(
            List(true, false),
            List(-1, 300),
            List('a', '\uffff'),
            List(0, -1),
            List(1L, Long.MinValue),
            List(1.5f),
            List(-0.0)
          ),
          listsHex
        ) && roundTrip(noLists, "") &&
        assertTrue(
          fieldsOf(codecOf[Lists]).map(field => (field.label, field.tpe)) == IndexedSeq(
            (FieldLabel.Repeated, ProtoType.Scalar("bool")),
            (FieldLabel.Repeated, ProtoType.Scalar("int32")),
            (FieldLabel.Repeated, ProtoType.Scalar("uint32")),
            (FieldLabel.Repeated, ProtoType.Scalar("int32")),
            (FieldLabel.Repeated, ProtoType.Scalar("int64")),
            (FieldLabel.Repeated, ProtoType.Scalar("float")),
            (FieldLabel.Repeated, ProtoType.Scalar("double"))
          )
        )
      },
      test("arrays of every primitive are read by index and decode to primitive arrays") {
        val value = Arrays(
          Array(true, false),
          Array[Short](-1, 300),
          Array('a', '\uffff'),
          Array(0, -1),
          Array(1L, Long.MinValue),
          Array(1.5f),
          Array(-0.0)
        )
        val decoded = codecOf[Arrays].decode(codecOf[Arrays].encode(value)).toOption.get
        roundTrip(value, listsHex) &&
        assertTrue(
          decoded.bools.getClass == classOf[Array[Boolean]],
          decoded.shorts.getClass == classOf[Array[Short]],
          decoded.chars.getClass == classOf[Array[Char]],
          decoded.ints.getClass == classOf[Array[Int]],
          decoded.longs.getClass == classOf[Array[Long]],
          decoded.floats.getClass == classOf[Array[Float]],
          decoded.doubles.getClass == classOf[Array[Double]]
        )
      },
      test("every collection type is a repeated field") {
        val value = Collections(
          List(1),
          Vector(2),
          Set(3),
          Array(4),
          ArraySeq(5),
          Chunk(6),
          IArray(7),
          Seq(8),
          IndexedSeq(9)
        )
        val decoded = codecOf[Collections].decode(codecOf[Collections].encode(value)).toOption.get
        roundTrip(value, "0a 01 01 12 01 02 1a 01 03 22 01 04 2a 01 05 32 01 06 3a 01 07 42 01 08 4a 01 09") &&
        roundTrip(
          Collections(
            Nil,
            Vector.empty,
            Set.empty,
            Array.empty,
            ArraySeq.empty,
            Chunk.empty,
            IArray.empty,
            Nil,
            Vector.empty
          ),
          ""
        ) &&
        assertTrue(
          decoded.array.getClass == classOf[Array[Int]],
          decoded.iArray.asInstanceOf[AnyRef].getClass == classOf[Array[Int]]
        ) &&
        decodes(
          "1a 02 01 01",
          Collections(
            Nil,
            Vector.empty,
            Set(1),
            Array.empty,
            ArraySeq.empty,
            Chunk.empty,
            IArray.empty,
            Nil,
            Vector.empty
          )
        )
      },
      test("strings and messages are one record per element") {
        roundTrip(
          Strings(List("a"), Vector(""), Set("b"), Array("c"), Chunk("d")),
          "0a 01 61 12 00 1a 01 62 22 01 63 2a 01 64"
        ) &&
        roundTrip(Points(List(Point(1, 0), Point(0, 0))), "0a 02 08 01 0a 00") &&
        roundTrip(List("x", "y"), "0a 01 78 0a 01 79", codecOf[List[String]])
      },
      test("enums are packed, through the generic codec") {
        roundTrip(Palette(List(Color.Green, Color.Red, Color.Blue)), "0a 03 01 00 02") &&
        decodes("08 01 0a 02 02 00", Palette(List(Color.Green, Color.Blue, Color.Red)))
      },
      test("a sequence of a newtype over Byte is a packed repeated field, not bytes") {
        roundTrip(SmallBytes(List(1, -1)), "0a 0b 01 ff ff ff ff ff ff ff ff ff 01") &&
        assertTrue(fieldsOf(codecOf[SmallBytes]).head.label == FieldLabel.Repeated)
      },
      test("unpacked records, packed runs and both mixed decode, in order") {
        decodes("20 01 22 02 02 03 20 04", noLists.copy(ints = List(1, 2, 3, 4))) &&
        decodes("35 00 00 80 3f 32 04 00 00 00 40", noLists.copy(floats = List(1.0f, 2.0f))) &&
        decodes("39 00 00 00 00 00 00 f0 3f", noLists.copy(doubles = List(1.0))) &&
        decodes("08 01 0a 01 00 08 01", noLists.copy(bools = List(true, false, true))) &&
        decodes("18 61 1a 01 62", noLists.copy(chars = List('a', 'b'))) &&
        decodes("10 05 12 01 06", noLists.copy(shorts = List(5, 6))) &&
        decodes("28 07 2a 01 08", noLists.copy(longs = List(7L, 8L))) &&
        decodes("22 00", noLists)
      },
      test("a packed fixed-width run must hold whole elements") {
        decodeError[Lists](
          "32 07 00 00 00 00 00 00 00",
          "Packed fixed32 field length 7 is not a multiple of 4",
          ".floats"
        ) &&
        decodeError[Lists](
          "3a 07 00 00 00 00 00 00 00",
          "Packed fixed64 field length 7 is not a multiple of 8",
          ".doubles"
        ) && {
          val fixed = Fixed.schema
            .deriving(ProtobufCodecDeriver)
            .instance(Fixed.ints, ProtobufCodec.sfixed32Codec)
            .instance(Fixed.longs, ProtobufCodec.fixed64Codec)
            .derive
          decodeError("0a 05 00 00 00 00 00", "Packed fixed32 field length 5 is not a multiple of 4", ".ints", fixed) &&
          decodeError("12 04 00 00 00 00", "Packed fixed64 field length 4 is not a multiple of 8", ".longs", fixed) &&
          roundTrip(Fixed(List(1), List(-1L)), "0a 04 01 00 00 00 12 08 ff ff ff ff ff ff ff ff", fixed) &&
          decodes("0d 02 00 00 00 11 01 00 00 00 00 00 00 00", Fixed(List(2), List(1L)), fixed)
        }
      },
      test("an element's error has its index, counted over every record of the field") {
        decodeError[Lists]("1a 04 41 f0 a2 04", "Expected a char code from 0 to 65535, got 70000", ".chars.at(1)") &&
        decodeError[Lists]("18 41 1a 03 f0 a2 04", "Expected a char code from 0 to 65535, got 70000", ".chars.at(1)") &&
        decodeError[Lists]("22 01 80", "Unexpected end of input", ".ints.at(0)") &&
        decodeError[Palette](
          "0a 02 01 07",
          "Unknown value 7 of enum zio.blocks.schema.protobuf.ProtobufCollectionSpec.Color",
          ".colors.at(1)"
        ) &&
        decodeError[Strings]("0a 01 61 0a 01 ff", "Invalid UTF-8 in string", ".list.at(1)") &&
        decodeError[Points]("0a 02 08 01 0a 01 08", "Unexpected end of input", ".points.at(1).x") &&
        decodeError[Points]("0a 05 08 01", "Length 5 exceeds the 2 remaining bytes", ".points.at(0)")
      },
      test("an absent repeated field is empty") {
        decodes("", noLists) && decodes("", Points(Nil))
      }
    ),
    suite("bytes")(
      test("a sequence of Byte is bytes, whatever its collection type") {
        val value = Blobs(
          Array[Byte](1, 2),
          Chunk[Byte](3),
          IArray(4.toByte),
          ArraySeq[Byte](5),
          List[Byte](6),
          Vector[Byte](-1),
          Set[Byte](7)
        )
        val decoded = codecOf[Blobs].decode(codecOf[Blobs].encode(value)).toOption.get
        roundTrip(value, "0a 02 01 02 12 01 03 1a 01 04 22 01 05 2a 01 06 32 01 ff 3a 01 07") &&
        roundTrip(Blobs(Array.empty, Chunk.empty, IArray.empty, ArraySeq.empty, Nil, Vector.empty, Set.empty), "") &&
        assertTrue(
          decoded.array.getClass == classOf[Array[Byte]],
          fieldsOf(codecOf[Blobs]).forall(field =>
            field.label == FieldLabel.Singular && field.tpe == ProtoType.Scalar("bytes")
          ),
          codecOf[Chunk[Byte]].descriptor == ProtoType.Scalar("bytes"),
          codecOf[Chunk[Byte]].kind == CodecKind.Scalar
        )
      },
      test("an empty bytes field is left out and absent bytes are empty") {
        roundTrip(Chunk[Byte](0), "0a 01 00", codecOf[Chunk[Byte]]) &&
        roundTrip(Chunk.empty[Byte], "", codecOf[Chunk[Byte]]) &&
        decodes("0a 00", Chunk.empty[Byte], codecOf[Chunk[Byte]])
      },
      test("a sequence of bytes is repeated bytes") {
        roundTrip(BlobList(List(Array[Byte](1), Array.empty[Byte])), "0a 01 01 0a 00") &&
        assertTrue(
          fieldsOf(codecOf[BlobList]) == IndexedSeq(
            FieldDef("blobs", 1, FieldLabel.Repeated, ProtoType.Scalar("bytes"))
          )
        )
      },
      test("bytes longer than the remaining input fail before they are copied") {
        decodeError[Blobs]("0a 05 01", "Length 5 exceeds the 1 remaining bytes", ".array")
      }
    ),
    suite("map<> fields")(
      test("every key that proto3 allows gives a map<> field, whose entries write zero keys and values") {
        val uuid  = UUID.fromString("00000000-0000-0000-0000-000000000001")
        val value = ScalarKeys(
          Map("a"              -> 1),
          Map(0                -> ""),
          Map(1L               -> 0.5),
          Map(false            -> 0),
          Map('a'              -> 1),
          Map(uuid             -> 0),
          Map(DayOfWeek.MONDAY -> 0L)
        )
        val hex = "0a 05 0a 01 61 10 01 12 04 08 00 12 00 1a 0b 08 01 11 00 00 00 00 00 00 e0 3f 22 04 08 00 10 00 " +
          "2a 04 08 61 10 01 " + lengthDelimited("32", string("0a", uuid.toString) + " 10 00") + " 3a 04 08 01 10 00"
        roundTrip(value, hex) &&
        assertTrue(
          fieldsOf(codecOf[ScalarKeys]).map(field => (field.label, field.tpe)) == IndexedSeq(
            (FieldLabel.Map(ProtoType.Scalar("string")), ProtoType.Scalar("int32")),
            (FieldLabel.Map(ProtoType.Scalar("int32")), ProtoType.Scalar("string")),
            (FieldLabel.Map(ProtoType.Scalar("int64")), ProtoType.Scalar("double")),
            (FieldLabel.Map(ProtoType.Scalar("bool")), ProtoType.Scalar("int32")),
            (FieldLabel.Map(ProtoType.Scalar("uint32")), ProtoType.Scalar("int32")),
            (FieldLabel.Map(ProtoType.Scalar("string")), ProtoType.Scalar("int32")),
            (FieldLabel.Map(ProtoType.Scalar("int32")), ProtoType.Scalar("int64"))
          ),
          codecOf[ScalarKeys].kind == CodecKind.Message,
          codecOf[Map[String, Int]].kind == CodecKind.Map
        )
      },
      test("entries decode with their fields in any order, absent fields as zero values and unknown fields skipped") {
        decodes("0a 05 10 01 0a 01 61", Scores(Map("a" -> 1))) &&
        decodes("0a 02 10 05", Scores(Map("" -> 5))) &&
        decodes("0a 03 0a 01 61", Scores(Map("a" -> 0))) &&
        decodes("0a 00", Scores(Map("" -> 0))) &&
        decodes("0a 07 0a 01 61 18 05 10 01", Scores(Map("a" -> 1))) &&
        decodes("0a 08 0a 01 62 10 01 0a 01 61", Scores(Map("a" -> 1)))
      },
      test("Byte and Short keys and values and Unit values move through their registers") {
        roundTrip(
          SmallMaps(Map((-1: Byte) -> (300: Short)), Map("a" -> ())),
          "0a 0e 08 ff ff ff ff ff ff ff ff ff 01 10 ac 02 12 05 0a 01 61 12 00"
        ) &&
        decodes("0a 00 12 00", SmallMaps(Map((0: Byte) -> (0: Short)), Map("" -> ()))) &&
        assertTrue(
          fieldsOf(codecOf[SmallMaps]).map(field => (field.label, field.tpe)) == IndexedSeq(
            (FieldLabel.Map(ProtoType.Scalar("int32")), ProtoType.Scalar("int32")),
            (FieldLabel.Map(ProtoType.Scalar("string")), ProtoType.Empty)
          )
        )
      },
      test("a later entry with an equal key replaces the earlier one") {
        decodes("0a 05 0a 01 61 10 01 0a 05 0a 01 62 10 03 0a 05 0a 01 61 10 02", Scores(Map("a" -> 2, "b" -> 3)))
      },
      test("an entry's error has the entry's index, or the key of a value whose key came first") {
        decodeError[Scores]("0a 02 0a 01", "Length 1 exceeds the 0 remaining bytes", ".m.at(0)") &&
        decodeError[Scores]("0a 03 0a 01 ff", "Invalid UTF-8 in string", ".m.at(0)") &&
        decodeError[Map[String, Char]](
          "0a 07 0a 01 61 10 f0 a2 04",
          "Expected a char code from 0 to 65535, got 70000",
          """.atKey("a")"""
        ) &&
        decodeError[Map[String, Char]](
          "0a 05 0a 01 61 10 00 0a 07 10 f0 a2 04 0a 01 62",
          "Expected a char code from 0 to 65535, got 70000",
          ".at(1)"
        ) &&
        decodeError[Map[String, Point]](
          "0a 05 0a 01 61 12 00 0a 06 0a 01 62 12 01 08",
          "Unexpected end of input",
          """.atKey("b").x"""
        ) &&
        decodeError[Map[Point, Point]](
          "0a 06 0a 02 08 01 12 00 0a 04 12 02 08 80",
          "Unexpected end of input",
          ".at(1).x"
        )
      }
    ),
    suite("declared entries")(
      test("every other key gives a repeated field of entry messages that follow 4.3's presence") {
        val value = DeclaredKeys(
          Map(0.0               -> ""),
          Map(1.5f              -> 0),
          Map(Chunk[Byte](1)    -> 2),
          Map(Color.Blue        -> 1),
          Map(Point(0, 0)       -> 0),
          Map(Instant.EPOCH     -> 1),
          Map(Option.empty[Int] -> "x")
        )
        val entries = fieldsOf(codecOf[DeclaredKeys]).map { field =>
          val entry = messageIn(field.tpe)
          (field.label, entry.kind, entry.baseName, entry.fields.map(f => (f.name, f.number, f.label)))
        }
        val keyValue = IndexedSeq(("key", 1, FieldLabel.Singular), ("value", 2, FieldLabel.Singular))
        roundTrip(
          value,
          "0a 00 12 05 0d 00 00 c0 3f 1a 05 0a 01 01 10 02 22 04 08 02 10 01 2a 02 0a 00 32 04 0a 00 10 01 3a 05 0a 00 12 01 78"
        ) &&
        assertTrue(
          entries == IndexedSeq(
            (FieldLabel.Repeated, MessageKind.Entry, "MapDoubleStringEntry", keyValue),
            (FieldLabel.Repeated, MessageKind.Entry, "MapFloatIntEntry", keyValue),
            (FieldLabel.Repeated, MessageKind.Entry, "MapChunkByteIntEntry", keyValue),
            (FieldLabel.Repeated, MessageKind.Entry, "MapColorIntEntry", keyValue),
            (FieldLabel.Repeated, MessageKind.Entry, "MapPointIntEntry", keyValue),
            (FieldLabel.Repeated, MessageKind.Entry, "MapInstantIntEntry", keyValue),
            (FieldLabel.Repeated, MessageKind.Entry, "MapOptionIntStringEntry", keyValue)
          ),
          messageIn(fieldsOf(codecOf[DeclaredKeys]).head.tpe).key.role == DefRole.Entry,
          messageIn(fieldsOf(codecOf[DeclaredKeys]).head.tpe).fields.map(_.tpe) ==
            IndexedSeq(ProtoType.Scalar("double"), ProtoType.Scalar("string"))
        )
      },
      test("a declared entry keeps the key -0.0 and leaves out the key 0.0") {
        val encoded = codecOf[DeclaredKeys].encode(
          DeclaredKeys(Map(-0.0 -> "x"), Map.empty, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty)
        )
        val decoded = codecOf[DeclaredKeys].decode(encoded).toOption.get
        assertTrue(
          toHex(encoded) == "0a 0c 09 00 00 00 00 00 00 00 80 12 01 78",
          doubleBits(decoded.doubles.keys.head) == doubleBits(-0.0)
        )
      },
      test("an absent key or value of a declared entry takes its absent value") {
        decodes(
          "0a 00 12 00 1a 00 22 00 2a 00 32 00 3a 00",
          DeclaredKeys(
            Map(0.0               -> ""),
            Map(0.0f              -> 0),
            Map(Chunk.empty[Byte] -> 0),
            Map(Color.Red         -> 0),
            Map(Point(0, 0)       -> 0),
            Map(Instant.EPOCH     -> 0),
            Map(Option.empty[Int] -> "")
          )
        )
      }
    ),
    suite("value wrappers")(
      test("every non-singular value in a singular position is wrapped in a message with one field") {
        val value =
          Wrapped(Some(Some(1)), Some(Nil), List(None), List(Nil), List(Map.empty), Map("a" -> Nil), Left(None))
        val fields         = fieldsOf(codecOf[Wrapped])
        val optionIntValue = messageIn(fields(0).tpe)
        val listIntValue   = messageIn(fields(1).tpe)
        val mapValue       = messageIn(fields(4).tpe)
        val either         = messageIn(fields(6).tpe)
        roundTrip(value, "0a 02 08 01 12 00 1a 00 22 00 2a 00 32 05 0a 01 61 12 00 3a 02 0a 00") &&
        roundTrip(
          Wrapped(None, None, Nil, Nil, Nil, Map.empty, Right("b")),
          "3a 03 12 01 62"
        ) &&
        assertTrue(
          fields.map(field => (field.name, field.label)) == IndexedSeq(
            ("opt_opt", FieldLabel.Optional),
            ("opt_list", FieldLabel.Optional),
            ("list_opt", FieldLabel.Repeated),
            ("list_list", FieldLabel.Repeated),
            ("list_map", FieldLabel.Repeated),
            ("map_list", FieldLabel.Map(ProtoType.Scalar("string"))),
            ("either", FieldLabel.Singular)
          ),
          optionIntValue.baseName == "OptionIntValue",
          optionIntValue.kind == MessageKind.Wrapper,
          optionIntValue.key.role == DefRole.Wrapper,
          optionIntValue.fields == IndexedSeq(FieldDef("value", 1, FieldLabel.Optional, ProtoType.Scalar("int32"))),
          listIntValue.baseName == "ListIntValue",
          listIntValue.fields == IndexedSeq(FieldDef("value", 1, FieldLabel.Repeated, ProtoType.Scalar("int32"))),
          messageIn(fields(2).tpe).baseName == "OptionIntValue",
          messageIn(fields(3).tpe).baseName == "ListIntValue",
          mapValue.baseName == "MapStringIntValue",
          mapValue.fields ==
            IndexedSeq(FieldDef("value", 1, FieldLabel.Map(ProtoType.Scalar("string")), ProtoType.Scalar("int32"))),
          messageIn(fields(5).tpe).baseName == "ListIntValue",
          either.kind == MessageKind.Oneof,
          either.baseName == "EitherOptionIntString",
          either.oneofMembers.map(member => (member.name, member.number)) == IndexedSeq(("left", 1), ("right", 2)),
          messageIn(either.oneofMembers.head.tpe).baseName == "OptionIntValue"
        )
      },
      test("a wrapper decoded from zero bytes gives the absent value of what it holds") {
        decodes(
          "0a 00 12 00 1a 00 22 00 2a 00 32 03 0a 01 61 3a 02 0a 00",
          Wrapped(Some(None), Some(Nil), List(None), List(Nil), List(Map.empty), Map("a" -> Nil), Left(None))
        )
      },
      test("an error inside a wrapper has the path of what it holds, with no segment of its own") {
        decodeError[Wrapped]("0a 02 08 80", "Unexpected end of input", ".optOpt.when[Some].when[Some]") &&
        decodeError[Wrapped]("22 02 0a 01", "Length 1 exceeds the 0 remaining bytes", ".listList.at(0)") &&
        decodeError[Wrapped]("22 03 0a 01 80", "Unexpected end of input", ".listList.at(0).at(0)") &&
        decodeError[Wrapped]("3a 04 0a 02 08 80", "Unexpected end of input", ".either.when[Left].when[Some]")
      }
    ),
    suite("integer encodings of elements, keys and values")(
      test("each Int encoding applies through $(_.xs.each), $(_.m.eachKey) and $(_.m.eachValue)") {
        intEncodings.map { case (name, codec, fixed, minusOne, one) =>
          val derived = IntCollections.schema
            .deriving(ProtobufCodecDeriver)
            .instance(IntCollections.each, codec)
            .instance(IntCollections.keys, codec)
            .instance(IntCollections.values, codec)
            .derive
          val (keyTag, valueTag) = if (fixed) ("0d", "15") else ("08", "10")
          val fields             = fieldsOf(derived)
          assertTrue(
            name.nonEmpty,
            fields(0).tpe == codec.descriptor,
            fields(1).label == FieldLabel.Map(codec.descriptor),
            fields(1).tpe == codec.descriptor
          ) && roundTrip(
            IntCollections(List(-1, 1), Map(-1 -> 1)),
            overriddenHex(minusOne, one, keyTag, valueTag),
            derived
          )
        }.reduce(_ && _)
      },
      test("each Long encoding applies through $(_.xs.each), $(_.m.eachKey) and $(_.m.eachValue)") {
        longEncodings.map { case (name, codec, fixed, minusOne, one) =>
          val derived = LongCollections.schema
            .deriving(ProtobufCodecDeriver)
            .instance(LongCollections.each, codec)
            .instance(LongCollections.keys, codec)
            .instance(LongCollections.values, codec)
            .derive
          val (keyTag, valueTag) = if (fixed) ("09", "11") else ("08", "10")
          assertTrue(name.nonEmpty, fieldsOf(derived)(0).tpe == codec.descriptor) &&
          roundTrip(
            LongCollections(List(-1L, 1L), Map(-1L -> 1L)),
            overriddenHex(minusOne, one, keyTag, valueTag),
            derived
          )
        }.reduce(_ && _)
      },
      test("an optic override changes only its own position") {
        val derived = IntCollections.schema
          .deriving(ProtobufCodecDeriver)
          .instance(IntCollections.keys, ProtobufCodec.sint32Codec)
          .derive
        roundTrip(
          IntCollections(List(-1), Map(-1 -> -1)),
          "0a 0a ff ff ff ff ff ff ff ff ff 01 12 0d 08 01 10 ff ff ff ff ff ff ff ff ff 01",
          derived
        )
      }
    )
  )
}
