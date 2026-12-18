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
import zio.blocks.chunk.Chunk
import zio.blocks.schema.{Schema, SchemaBaseSpec}
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.schema.protobuf.internal.ProtobufReader
import zio.test._

object ProtobufMergeSpec extends SchemaBaseSpec {
  case class Node(next: Option[Node])
  object Node {
    implicit val schema: Schema[Node] = Schema.derived
  }

  case class Bag(items: List[Int])
  object Bag {
    implicit val schema: Schema[Bag] = Schema.derived
  }

  case class Holder(bag: Bag)
  object Holder {
    implicit val schema: Schema[Holder] = Schema.derived
  }

  case class Packed(typeUrl: String, value: Chunk[Byte])
  object Packed {
    implicit val schema: Schema[Packed] = Schema.derived
  }

  case class Opt(name: String, value: Packed)
  object Opt {
    implicit val schema: Schema[Opt] = Schema.derived
  }

  case class Address(street: String)
  object Address {
    implicit val schema: Schema[Address] = Schema.derived
  }

  case class Person(name: String, age: Int, address: Address)
  object Person {
    implicit val schema: Schema[Person] = Schema.derived
  }

  case class Place(street: String, city: String)
  object Place {
    implicit val schema: Schema[Place] = Schema.derived
  }

  case class Trip(from: Place)
  object Trip {
    implicit val schema: Schema[Trip] = Schema.derived
  }

  case class Deep(y: Int, z: Int)
  object Deep {
    implicit val schema: Schema[Deep] = Schema.derived
  }

  case class Inner(x: Int, deep: Deep)
  object Inner {
    implicit val schema: Schema[Inner] = Schema.derived
  }

  case class Outer(a: Inner, n: Int, b: Inner)
  object Outer {
    implicit val schema: Schema[Outer] = Schema.derived
  }

  sealed trait Contact
  object Contact {
    case class Email(address: String, verified: Boolean) extends Contact
    case class Phone(number: String)                     extends Contact

    implicit val schema: Schema[Contact] = Schema.derived
  }

  case class Card(contact: Contact, note: String)
  object Card {
    implicit val schema: Schema[Card] = Schema.derived
  }

  private[this] def varint(value: Int): Array[Byte] = {
    val out = new scala.collection.mutable.ArrayBuffer[Byte]
    var v   = value
    while ((v & ~0x7f) != 0) {
      out += ((v & 0x7f) | 0x80).toByte
      v >>>= 7
    }
    out += v.toByte
    out.toArray
  }

  /**
   * X_depth of 14.1: X_0 is empty and X_k is `0a <len> X_(k-1) 0a 00`, two
   * occurrences of `next` per level.
   */
  private[this] def chain(depth: Int): Array[Byte] = {
    var body = Array.emptyByteArray
    var idx  = 0
    while (idx < depth) {
      body = Array[Byte](0x0a) ++ varint(body.length) ++ body ++ Array[Byte](0x0a, 0x00)
      idx += 1
    }
    body
  }

  /** `Node` with `depth` nested `Some`s. */
  private[this] def nested(depth: Int): Node = (1 to depth).foldLeft(Node(None))((node, _) => Node(Some(node)))

  private[this] def occurrences(count: Int): Array[Byte] = {
    val bytes = new Array[Byte](count * 4)
    var idx   = 0
    while (idx < count) {
      bytes(idx * 4) = 0x0a
      bytes(idx * 4 + 1) = 0x02
      bytes(idx * 4 + 2) = 0x08
      bytes(idx * 4 + 3) = 0x07
      idx += 1
    }
    bytes
  }

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufMergeSpec")(
    suite("adversarial inputs")(
      test("the X99 chain of Node(next: Option[Node]) decodes to 99 nested Somes") {
        val bytes = chain(99)
        assertTrue(bytes.length < 500) && decodesTo(codecOf[Node].decode(bytes), nested(99))
      } @@ TestAspect.timeout(10.seconds),
      test("100,000 occurrences of one message field decode to one merged message") {
        decodesTo(codecOf[Holder].decode(occurrences(100000)), Holder(Bag(List.fill(100000)(7))))
      } @@ TestAspect.timeout(10.seconds),
      test("the range stack grows for many occurrences and shrinks back to its initial size in reset") {
        val reader = new ProtobufReader
        val many   = occurrences(100000)
        reader.reset(many, 0, many.length)
        val decoded = codecOf[Holder].rootMessage.readBody(reader)
        val grown   = reader.rangeCapacity
        val medium  = occurrences(1000)
        reader.reset(medium, 0, medium.length)
        val shrunk = reader.rangeCapacity
        codecOf[Holder].rootMessage.readBody(reader): Unit
        val kept = reader.rangeCapacity
        reader.reset(medium, 0, medium.length)
        assertTrue(
          decoded == Holder(Bag(List.fill(100000)(7))),
          grown > ProtobufReader.MaxRetainedRanges,
          shrunk == ProtobufReader.InitialRanges,
          kept > ProtobufReader.InitialRanges,
          kept <= ProtobufReader.MaxRetainedRanges,
          reader.rangeCapacity == kept
        )
      } @@ TestAspect.timeout(10.seconds)
    ),
    suite("occurrences of a message field")(
      test("a field split across two occurrences fails at the field") {
        decodeError[Opt]("12 01 0a 12 02 01 61", "Unexpected end of input", ".value.typeUrl")
      },
      test("a later occurrence's explicit zero clears an earlier value, as protobuf-java merges") {
        val decoded = codecOf[Person].decode(fromHex("1a 03 0a 01 61 1a 02 0a 00"))
        assertTrue(decoded.map(_.address) == Right(Address(""))) &&
        decodes("0a 03 0a 01 61 0a 03 12 01 62", Trip(Place("a", "b")))
      },
      test("merges nest across occurrences interleaved with other fields") {
        decodes(
          "0a 02 08 01 10 05 0a 04 12 02 08 02 1a 02 08 03 0a 04 12 02 10 04 10 06",
          Outer(Inner(1, Deep(2, 4)), 6, Inner(3, Deep(0, 0)))
        )
      },
      test("packed and unpacked runs of a repeated field spread over occurrences append in order") {
        decodes("0a 04 0a 02 01 02 0a 02 08 03 0a 03 0a 01 04", Holder(Bag(List(1, 2, 3, 4))))
      },
      test("a packed run cannot reach past its occurrence") {
        decodeError[Holder]("0a 03 0a 02 01 0a 01 02", "Length 2 exceeds the 1 remaining bytes", ".bag.items")
      },
      test("scalars at the root take the last value and message fields at the root merge") {
        decodes("0a 01 61 0a 01 62 10 01 10 02", Person("b", 2, Address(""))) &&
        decodes("1a 03 0a 01 61 0a 01 6e 1a 03 0a 01 63", Person("n", 0, Address("c"))) &&
        decodes("0a 03 0a 01 61 0a 00 0a 03 12 01 63", Trip(Place("a", "c")))
      }
    ),
    suite("oneof members")(
      test("occurrences of the same case merge") {
        decodes("0a 03 0a 01 61 0a 02 10 01", Contact.Email("a", true): Contact) &&
        decodes("0a 05 0a 03 0a 01 61 12 01 6e 0a 04 0a 02 10 01", Card(Contact.Email("a", true), "n"))
      },
      test("a case, another case and the first case again keep only the last occurrence") {
        decodes("0a 03 0a 01 61 12 03 0a 01 31 0a 02 10 01", Contact.Email("", true): Contact)
      },
      test("the ranges of a superseded case are not decoded") {
        decodes("0a 03 0a 01 ff 12 03 0a 01 31", Contact.Phone("1"): Contact) &&
        decodeError[Contact]("12 03 0a 01 31 0a 03 0a 01 ff", "Invalid UTF-8 in string", ".when[Email].address")
      }
    )
  )
}
