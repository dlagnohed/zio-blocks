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
import zio.blocks.schema.{Schema, SchemaBaseSpec}
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.schema.protobuf.internal.ProtobufWriter
import zio.test._

object ProtobufWireSpec extends SchemaBaseSpec {
  case class Sample(id: Int, name: String, score: Double, flag: Boolean, big: Long)
  object Sample {
    implicit val schema: Schema[Sample] = Schema.derived
  }

  case class VarintBox(n: Long)
  object VarintBox {
    implicit val schema: Schema[VarintBox] = Schema.derived
  }

  case class Narrow(n: Int)
  object Narrow {
    implicit val schema: Schema[Narrow] = Schema.derived
  }

  case class Text(s: String)
  object Text {
    implicit val schema: Schema[Text] = Schema.derived
  }

  case class Wrap(inner: Text)
  object Wrap {
    implicit val schema: Schema[Wrap] = Schema.derived
  }

  case class Wrap2(wrap: Wrap, n: Int)
  object Wrap2 {
    implicit val schema: Schema[Wrap2] = Schema.derived
  }

  case class NoFields()
  object NoFields {
    implicit val schema: Schema[NoFields] = Schema.derived
  }

  case class Holder(inner: NoFields)
  object Holder {
    implicit val schema: Schema[Holder] = Schema.derived
  }

  case class Node(next: Option[Node])
  object Node {
    implicit val schema: Schema[Node] = Schema.derived
  }

  /**
   * `depth` nested `next` fields around `innermost`, the body of the deepest
   * `Node`.
   */
  private[this] def nestedNodes(depth: Int, innermost: Array[Byte]): Array[Byte] = {
    var body = innermost
    var idx  = 0
    while (idx < depth) {
      val length = body.length
      val prefix =
        if (length < 0x80) Array[Byte](0x0a, length.toByte)
        else Array[Byte](0x0a, ((length & 0x7f) | 0x80).toByte, (length >>> 7).toByte)
      body = prefix ++ body
      idx += 1
    }
    body
  }

  /** `Node` with `depth` nested `Some`s. */
  private[this] def nested(depth: Int): Node = (1 to depth).foldLeft(Node(None))((node, _) => Node(Some(node)))

  private[this] val sample = Sample(150, "ab", 1.0, true, -1L)

  private[this] def repeat(hex: String, count: Int): String = List.fill(count)(hex).mkString(" ")

  private[this] def x(count: Int): Array[Byte] = Array.fill(count)('x'.toByte)

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufWireSpec")(
    suite("varints")(
      test("64-bit varints of every length round trip") {
        (1 to 10).map { length =>
          val smallest    = 1L << (7 * (length - 1))
          val largest     = if (length == 10) -1L else (1L << (7 * length)) - 1L
          val smallestHex = "08 " + "80 " * (length - 1) + "01"
          val largestHex  = "08 " + "ff " * (length - 1) + (if (length == 10) "01" else "7f")
          roundTrip(VarintBox(smallest), smallestHex) && roundTrip(VarintBox(largest), largestHex)
        }.reduce(_ && _)
      },
      test("32-bit varints of every length round trip") {
        (1 to 5).map { length =>
          val smallest    = 1 << (7 * (length - 1))
          val largest     = if (length == 5) -1 else (1 << (7 * length)) - 1
          val smallestHex = "08 " + "80 " * (length - 1) + "01"
          val largestHex  = "08 " + "ff " * (length - 1) + (if (length == 5) "0f" else "7f")
          roundTrip(smallest, smallestHex, ProtobufCodec.uint32Codec) &&
          roundTrip(largest, largestHex, ProtobufCodec.uint32Codec)
        }.reduce(_ && _)
      },
      test("an overlong varint decodes") {
        decodes("08 81 80 80 80 80 80 80 80 80 00", VarintBox(1L)) &&
        decodes("08 80 80 80 80 00", Narrow(0)) &&
        decodes("88 80 80 80 00 05", Narrow(5))
      },
      test("a 32-bit field keeps the low 32 bits of a longer varint, as protobuf-java does") {
        decodes("08 81 80 80 80 10", Narrow(1)) &&
        decodes("08 ff ff ff ff 7f", Narrow(-1))
      },
      test("a varint of more than 10 bytes is malformed") {
        decodeError[VarintBox]("08 " + repeat("ff", 10) + " 01", "Malformed varint", ".n") &&
        decodeError[Narrow]("08 " + repeat("ff", 10) + " 01", "Malformed varint", ".n") &&
        decodeError[VarintBox](repeat("ff", 10) + " 01", "Malformed varint", ".")
      },
      test("a varint cut off by the end of the input fails") {
        decodeError[VarintBox]("08 " + repeat("ff", 9), "Unexpected end of input", ".n") &&
        decodeError[VarintBox]("ff", "Unexpected end of input", ".")
      }
    ),
    suite("truncation")(
      test("every prefix of a record decodes at a field boundary and fails inside a field") {
        val bytes    = codecOf[Sample].encode(sample)
        val complete = Map(
          0  -> Sample(0, "", 0.0, false, 0L),
          3  -> Sample(150, "", 0.0, false, 0L),
          7  -> Sample(150, "ab", 0.0, false, 0L),
          16 -> Sample(150, "ab", 1.0, false, 0L),
          18 -> Sample(150, "ab", 1.0, true, 0L),
          29 -> sample
        )
        def failure(length: Int): String =
          if (length < 3) "Unexpected end of input at: .id"
          else if (length == 4) "Unexpected end of input at: .name"
          else if (length == 5) "Length 2 exceeds the 0 remaining bytes at: .name"
          else if (length == 6) "Length 2 exceeds the 1 remaining bytes at: .name"
          else if (length < 16) "Unexpected end of input at: .score"
          else if (length == 17) "Unexpected end of input at: .flag"
          else "Unexpected end of input at: .big"
        assertTrue(
          toHex(bytes) == "08 96 01 12 02 61 62 19 00 00 00 00 00 00 f0 3f 20 01 28 ff ff ff ff ff ff ff ff ff 01"
        ) && (0 to 29).map { length =>
          val prefix = bytes.take(length)
          complete.get(length) match {
            case Some(value) => decodesTo(codecOf[Sample].decode(prefix), value)
            case _           => assertTrue(codecOf[Sample].decode(prefix).left.map(_.getMessage) == Left(failure(length)))
          }
        }.reduce(_ && _)
      },
      test("a length beyond the remaining bytes fails before anything is allocated") {
        decodeError[Sample]("12 05 61", "Length 5 exceeds the 1 remaining bytes", ".name") &&
        decodeError[Sample]("12 ff ff ff ff 0f", "Length 4294967295 exceeds the 0 remaining bytes", ".name") &&
        decodeError[Sample]("12 80 80 80 80 08", "Length 2147483648 exceeds the 0 remaining bytes", ".name") &&
        decodeError[Wrap]("0a 05 0a 01", "Length 5 exceeds the 2 remaining bytes", ".inner") &&
        decodeError[Wrap]("0a 02 0a 05", "Length 5 exceeds the 0 remaining bytes", ".inner.s")
      }
    ),
    suite("unknown fields and wire types")(
      test("unknown fields of every wire type are skipped") {
        decodes(
          "78 96 01 79 01 02 03 04 05 06 07 08 08 96 01 7a 03 01 02 03 7d 01 02 03 04 7b 08 01 7c f8 ff ff ff 0f 01 12 01 61",
          Sample(150, "a", 0.0, false, 0L)
        )
      },
      test("a known number with another wire type is skipped") {
        decodes(
          "0a 01 05 0d 01 02 03 04 09 01 02 03 04 05 06 07 08 0b 0c 10 05 1d 00 00 80 3f 12 01 61",
          Sample(0, "a", 0.0, false, 0L)
        )
      },
      test("a truncated unknown field fails at the message") {
        decodeError[Sample]("78", "Unexpected end of input", ".") &&
        decodeError[Sample]("79 01 02", "Unexpected end of input", ".") &&
        decodeError[Sample]("7a 05 01", "Length 5 exceeds the 1 remaining bytes", ".") &&
        decodeError[Sample]("7d 01", "Unexpected end of input", ".") &&
        decodeError[Wrap]("0a 01 78", "Unexpected end of input", ".inner")
      },
      test("a tag with field number 0 is invalid") {
        decodeError[Sample]("00", "Invalid tag 0", ".") &&
        decodeError[Sample]("02", "Invalid tag 2", ".") &&
        decodeError[Sample]("08 01 80 80 80 80 00", "Invalid tag 0", ".") &&
        decodeError[Wrap]("0a 01 00", "Invalid tag 0", ".inner")
      },
      test("wire types 6 and 7 are invalid") {
        decodeError[Sample]("2e", "Invalid wire type 6 in tag 46", ".") &&
        decodeError[Sample]("2f", "Invalid wire type 7 in tag 47", ".") &&
        decodeError[Sample]("0e", "Invalid wire type 6 in tag 14", ".")
      }
    ),
    suite("UTF-8")(
      test("valid UTF-8 at the boundaries of each length decodes") {
        roundTrip(Text("\u0000\u007f"), "0a 02 00 7f") &&
        roundTrip(Text("\u0080\u07ff"), "0a 04 c2 80 df bf") &&
        roundTrip(Text("\u0800\ud7ff\ue000\uffff"), "0a 0c e0 a0 80 ed 9f bf ee 80 80 ef bf bf") &&
        roundTrip(Text("\ud800\udc00\udbff\udfff"), "0a 08 f0 90 80 80 f4 8f bf bf")
      },
      test("invalid UTF-8 fails") {
        List(
          "c0 80",
          "c1 bf",
          "e0 80 80",
          "e0 9f bf",
          "ed a0 80",
          "ed bf bf",
          "f0 80 80 80",
          "f0 8f bf bf",
          "f4 90 80 80",
          "f5 80 80 80",
          "f8 88 80 80 80",
          "ff",
          "80",
          "bf",
          "c3 28",
          "e2 28 a1",
          "e2 82 28",
          "f0 28 8c bc",
          "f0 90 28 bc",
          "f0 90 8c 28",
          "c3",
          "e2 82",
          "f0 9f 98",
          "61 ed a0 80 62"
        ).map { bytes =>
          val length = fromHex(bytes).length
          decodeError[Text](f"0a $length%02x $bytes", "Invalid UTF-8 in string", ".s")
        }.reduce(_ && _)
      },
      test("a lone surrogate is written as ?") {
        encodes(Text("\udbff"), "0a 01 3f") && encodes(Text("\udc00a\ud800"), "0a 03 3f 61 3f")
      }
    ),
    suite("groups")(
      test("100 nested unknown groups decode") {
        decodes(repeat("0b", 100) + " " + repeat("0c", 100), NoFields())
      },
      test("101 nested unknown groups fail with the nesting error") {
        decodeError[NoFields](repeat("0b", 101) + " " + repeat("0c", 101), "Message nesting exceeds 100 levels", ".")
      },
      test("1,000,000 start-group bytes fail with the nesting error") {
        decodeErrorBytes(Array.fill(1000000)(0x0b.toByte), "Message nesting exceeds 100 levels", ".", codecOf[NoFields])
      } @@ TestAspect.timeout(10.seconds),
      test("an end-group tag of another field fails") {
        decodeError[NoFields]("0b 14", "End-group tag 20 does not match start-group tag 11", ".")
      },
      test("a group that is not closed fails") {
        decodeError[NoFields]("0b", "Unexpected end of input", ".")
      },
      test("an end-group tag at the top level of a message fails") {
        decodeError[NoFields]("0c", "Unexpected end-group tag 12", ".")
      },
      test("a group skips fields of every wire type and nested groups") {
        decodes("0b 08 96 01 11 01 02 03 04 05 06 07 08 1a 02 61 62 1d 01 02 03 04 23 24 0c 13 14", NoFields())
      },
      test("a group checks the tags and lengths inside it") {
        decodeError[NoFields]("0b 00", "Invalid tag 0", ".") &&
        decodeError[NoFields]("0b 0e", "Invalid wire type 6 in tag 14", ".") &&
        decodeError[NoFields]("0b 11 01", "Unexpected end of input", ".") &&
        decodeError[NoFields]("0b 1a 05 01", "Length 5 exceeds the 1 remaining bytes", ".") &&
        decodeError[NoFields]("0b 08", "Unexpected end of input", ".") &&
        decodeError[NoFields]("0b 13 0c", "End-group tag 12 does not match start-group tag 19", ".")
      },
      test("a group cannot reach past the field occurrence it starts in") {
        decodeError[Holder]("0a 01 0b", "Unexpected end of input", ".inner") &&
        decodeError[Holder]("0a 01 0b 0a 01 0c", "Unexpected end of input", ".inner")
      },
      test("99 nested messages and one group decode") {
        decodesTo(codecOf[Node].decode(nestedNodes(99, fromHex("13 14"))), nested(99))
      },
      test("99 nested messages and two groups fail with the nesting error") {
        decodeErrorBytes(
          nestedNodes(99, fromHex("13 13 14 14")),
          "Message nesting exceeds 100 levels",
          ".next.when[Some]" * 99,
          codecOf[Node]
        )
      }
    ),
    suite("writer")(
      test("a message body of 127 bytes takes a one-byte length") {
        val expected = fromHex("0a 7f 0a 7d") ++ x(125)
        roundTrip(Wrap(Text("x" * 125)), toHex(expected))
      },
      test("a message body of 128 bytes shifts the body for a two-byte length") {
        val expected = fromHex("0a 80 01 0a 7e") ++ x(126)
        roundTrip(Wrap(Text("x" * 126)), toHex(expected))
      },
      test("a message body of 16383 bytes takes a two-byte length") {
        val expected = fromHex("0a ff 7f 0a fc 7f") ++ x(16380)
        roundTrip(Wrap(Text("x" * 16380)), toHex(expected))
      },
      test("a message body of 16384 bytes shifts the body for a three-byte length") {
        val expected = fromHex("0a 80 80 01 0a fd 7f") ++ x(16381)
        roundTrip(Wrap(Text("x" * 16381)), toHex(expected))
      },
      test("nested bodies that both need a longer length are shifted twice") {
        val expected = fromHex("0a 83 01 0a 80 01 0a 7e") ++ x(126) ++ fromHex("10 07")
        roundTrip(Wrap2(Wrap(Text("x" * 126)), 7), toHex(expected))
      },
      test("a value larger than the pooled buffer grows it") {
        roundTrip(Text("y" * 100000)) && roundTrip(Wrap(Text("\u20ac" * 20000)))
      },
      test("every write grows a buffer that has no room left") {
        def written(write: ProtobufWriter => Unit): String = {
          val out = new ProtobufWriter(new Array[Byte](0))
          out.reset()
          write(out)
          val bytes = out.toByteArray
          out.release()
          toHex(bytes)
        }
        val lengthPrefixed = written { out =>
          val mark = out.beginLength()
          out.writeRaw(x(200))
          out.endLength(mark)
        }
        assertTrue(
          written(_.writeByte(1)) == "01",
          written(_.writeRaw(Array[Byte](3, 4, 5))) == "03 04 05",
          written(_.writeRaw(Array[Byte](9, 6, 7, 9), 1, 2)) == "06 07",
          written(_.writeVarint32(-1)) == "ff ff ff ff 0f",
          written(_.writeVarint64(-1L)) == "ff ff ff ff ff ff ff ff ff 01",
          written(_.writeInt32(-2)) == "fe ff ff ff ff ff ff ff ff 01",
          written(_.writeInt32(300)) == "ac 02",
          written(_.writeSInt32(-2)) == "03",
          written(_.writeSInt64(-2L)) == "03",
          written(_.writeFixed32(0x01020304)) == "04 03 02 01",
          written(_.writeFixed64(0x0102030405060708L)) == "08 07 06 05 04 03 02 01",
          written(_.writeFloat(1.0f)) == "00 00 80 3f",
          written(_.writeDouble(1.0)) == "00 00 00 00 00 00 f0 3f",
          written(_.writeBoolean(true)) == "01",
          written(_.writeBoolean(false)) == "00",
          written(_.writeString("h\u00e9\u20ac\ud83d\ude00\ud800")) == "0b 68 c3 a9 e2 82 ac f0 9f 98 80 3f",
          written(_.writeString("")) == "00",
          lengthPrefixed == toHex(fromHex("c8 01") ++ x(200))
        )
      },
      test("the writer is in use between reset and release") {
        val out    = new ProtobufWriter(new Array[Byte](4))
        val before = out.isInUse
        out.reset()
        val during = out.isInUse
        out.writeByte(7)
        val size = out.size
        out.release()
        assertTrue(!before, during, size == 1, !out.isInUse)
      }
    )
  )
}
