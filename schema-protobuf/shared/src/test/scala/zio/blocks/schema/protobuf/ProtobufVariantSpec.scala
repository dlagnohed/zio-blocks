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

import zio.blocks.maybe.Maybe
import zio.blocks.schema._
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.schema.protobuf.internal._
import zio.blocks.typeid.TypeId
import zio.test._

object ProtobufVariantSpec extends SchemaBaseSpec {
  private[this] final val Owner = "zio.blocks.schema.protobuf.ProtobufVariantSpec"

  case class Point(x: Int, y: Int)
  object Point {
    implicit val schema: Schema[Point] = Schema.derived
  }

  sealed trait Payment
  object Payment {
    case class Card(number: String) extends Payment
    case class Cash(amount: Int)    extends Payment
    case object Free                extends Payment

    implicit val schema: Schema[Payment] = Schema.derived
  }

  sealed trait Contact
  object Contact {
    case class Email(address: String, verified: Boolean) extends Contact
    @Modifier.config("protobuf.field-id", "7")
    case class Phone(number: String) extends Contact

    implicit val schema: Schema[Contact] = Schema.derived
  }

  sealed trait Animal
  object Animal {
    sealed trait Bird             extends Animal
    case class Parrot(words: Int) extends Bird
    case class Crow(age: Int)     extends Bird
    case class Dog(name: String)  extends Animal

    implicit val schema: Schema[Animal] = Schema.derived
  }

  sealed trait Shape
  object Shape {
    case class Circle(radius: Double) extends Shape
    sealed trait Named                extends Shape
    case object A                     extends Named
    case object B                     extends Named

    implicit val schema: Schema[Shape] = Schema.derived
  }

  case class Options(
    bool: Option[Boolean],
    byte: Option[Byte],
    short: Option[Short],
    int: Option[Int],
    long: Option[Long],
    float: Option[Float],
    double: Option[Double],
    char: Option[Char],
    unit: Option[Unit],
    string: Option[String]
  )
  object Options {
    implicit val schema: Schema[Options] = Schema.derived
  }

  case class Maybes(
    bool: Maybe[Boolean],
    byte: Maybe[Byte],
    short: Maybe[Short],
    int: Maybe[Int],
    long: Maybe[Long],
    float: Maybe[Float],
    double: Maybe[Double],
    char: Maybe[Char],
    unit: Maybe[Unit],
    string: Maybe[String]
  )
  object Maybes {
    implicit val schema: Schema[Maybes] = Schema.derived
  }

  case class Located(point: Option[Point], label: Maybe[Point])
  object Located {
    implicit val schema: Schema[Located] = Schema.derived
  }

  case class Result(e: Either[String, Int])
  object Result {
    implicit val schema: Schema[Result] = Schema.derived
  }

  case class Pair(e: Either[Point, Point])
  object Pair {
    implicit val schema: Schema[Pair] = Schema.derived
  }

  enum Color derives Schema {
    case Red
    @Modifier.config("protobuf.field-id", "5")
    case Green
    case Blue
  }

  enum Method derives Schema {
    case Card(number: String)
    @Modifier.config("protobuf.field-id", "5")
    case Cash
    case Transfer(iban: String)
  }

  sealed trait Pet
  object Pet {
    case object Cat extends Pet
    @Modifier.config("protobuf.field-id", "9")
    case object Dog extends Pet

    implicit val schema: Schema[Pet] = Schema.derived
  }

  sealed trait Tone
  object Tone {
    sealed trait Warm  extends Tone
    case object Red    extends Warm
    case object Orange extends Warm
    sealed trait Cool  extends Tone
    case object Blue   extends Cool
    case object Green  extends Cool

    implicit val schema: Schema[Tone] = Schema.derived
  }

  enum Priority derives Schema {
    @Modifier.config("protobuf.field-id", "1")
    case Low
    @Modifier.config("protobuf.field-id", "0")
    case Normal
    case High
  }

  enum Level derives Schema {
    case Off
    @Modifier.config("protobuf.field-id", "1000")
    case Max
  }

  case class Settings(color: Color, priority: Priority, level: Level, tone: Tone)
  object Settings {
    implicit val schema: Schema[Settings] = Schema.derived
  }

  sealed trait Expr
  object Expr {
    case class Lit(value: Int)              extends Expr
    case class Neg(expr: Expr)              extends Expr
    case class Add(left: Expr, right: Expr) extends Expr

    implicit val schema: Schema[Expr] = Schema.derived
  }

  case class Node(next: Option[Node])
  object Node {
    implicit val schema: Schema[Node] = Schema.derived
  }

  private[this] val union: Schema[Int | String] = Schema.derived

  private[this] def messageOf(codec: ProtobufCodec[?]): MessageDef = codec.descriptor match {
    case ProtoType.MessageRef(definition) => definition
    case other                            => throw new AssertionError(s"not a message: $other")
  }

  private[this] def enumOf(codec: ProtobufCodec[?]): EnumDef = codec.descriptor match {
    case ProtoType.EnumRef(definition) => definition
    case other                         => throw new AssertionError(s"not an enum: $other")
  }

  private[this] def members(codec: ProtobufCodec[?]): IndexedSeq[(String, Int)] =
    messageOf(codec).oneofMembers.map(member => (member.name, member.number))

  private[this] def values(codec: ProtobufCodec[?]): IndexedSeq[(String, Int)] =
    enumOf(codec).values.map(value => (value.name, value.number))

  private[this] val zeroOptions = Options(
    Some(false),
    Some(0: Byte),
    Some(0: Short),
    Some(0),
    Some(0L),
    Some(0.0f),
    Some(0.0),
    Some('\u0000'),
    Some(()),
    Some("")
  )

  private[this] val zeroOptionsHex =
    "08 00 10 00 18 00 20 00 28 00 35 00 00 00 00 39 00 00 00 00 00 00 00 00 40 00 4a 00 52 00"

  private[this] val someOptionsHex =
    "08 01 10 ff ff ff ff ff ff ff ff ff 01 18 ac 02 20 96 01 28 fe ff ff ff ff ff ff ff ff 01 " +
      "35 00 00 80 3f 39 00 00 00 00 00 00 f8 bf 40 7a 4a 00 52 01 73"

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufVariantSpec")(
    suite("oneof variants")(
      test("members are numbered from 1 in declaration order, and a case object is an empty message") {
        roundTrip(Payment.Card("x"): Payment, "0a 03 0a 01 78") &&
        roundTrip(Payment.Cash(0): Payment, "12 00") &&
        roundTrip(Payment.Free: Payment, "1a 00") &&
        assertTrue(
          members(codecOf[Payment]) == IndexedSeq(("card", 1), ("cash", 2), ("free", 3)),
          messageOf(codecOf[Payment]).kind == MessageKind.Oneof,
          messageOf(codecOf[Payment]).baseName == "Payment",
          messageOf(codecOf[Payment]).key == DefKey(TypeId.of[Payment], DefRole.Type),
          messageOf(codecOf[Payment]).oneofMembers.map(_.label).forall(_ == FieldLabel.Singular),
          codecOf[Payment].isRootMessage,
          codecOf[Payment].rootMessage eq codecOf[Payment]
        )
      },
      test("protobuf.field-id numbers a case, and a derivation override of the case term beats it") {
        val byDeriver = Contact.schema.derive(
          ProtobufCodecDeriver.withModifier(TypeId.of[Contact], "Phone", Modifier.config("protobuf.field-id", "4"))
        )
        val byBuilder = Contact.schema
          .deriving(ProtobufCodecDeriver)
          .modifier(TypeId.of[Contact], "Email", Modifier.config("protobuf.field-id", "3"))
          .derive
        roundTrip(Contact.Phone("1"): Contact, "3a 03 0a 01 31") &&
        roundTrip(Contact.Email("a", true): Contact, "0a 05 0a 01 61 10 01") &&
        roundTrip(Contact.Phone("1"): Contact, "22 03 0a 01 31", byDeriver) &&
        roundTrip(Contact.Email("", false): Contact, "1a 00", byBuilder) &&
        assertTrue(members(codecOf[Contact]) == IndexedSeq(("email", 1), ("phone", 7)))
      },
      test("decoding takes the case set last and skips unknown members") {
        decodes("0a 03 0a 01 61 3a 03 0a 01 31", Contact.Phone("1"): Contact) &&
        decodes("18 05 0a 00", Contact.Email("", false): Contact) &&
        decodes("12 01 00 0a 00", Contact.Email("", false): Contact)
      },
      test("a nested variant case is a member of that variant's message") {
        roundTrip(Animal.Parrot(3): Animal, "0a 04 0a 02 08 03") &&
        roundTrip(Animal.Crow(0): Animal, "0a 02 12 00") &&
        roundTrip(Animal.Dog(""): Animal, "12 00") &&
        decodeError[Animal]("0a 04 0a 02 08 80", "Unexpected end of input", ".when[Bird].when[Parrot].words") &&
        assertTrue(
          members(codecOf[Animal]) == IndexedSeq(("bird", 1), ("dog", 2)),
          messageOf(codecOf[Animal]).oneofMembers.head.tpe match {
            case ProtoType.MessageRef(bird) =>
              bird.kind == MessageKind.Oneof && bird.oneofMembers.map(_.name) == IndexedSeq("parrot", "crow")
            case _ => false
          }
        )
      },
      test("a nested enumeration case is an enum-typed member, written also for the value numbered 0") {
        roundTrip(Shape.A: Shape, "10 00") &&
        roundTrip(Shape.B: Shape, "10 01") &&
        roundTrip(Shape.Circle(0.0): Shape, "0a 00") &&
        roundTrip(Shape.Circle(1.0): Shape, "0a 09 09 00 00 00 00 00 00 f0 3f") &&
        decodeError[Shape]("10 07", s"Unknown value 7 of enum $Owner.Shape.Named", ".when[Named]") &&
        assertTrue(
          members(codecOf[Shape]) == IndexedSeq(("circle", 1), ("named", 2)),
          messageOf(codecOf[Shape]).oneofMembers(1).tpe match {
            case ProtoType.EnumRef(named) => named.values.map(_.name) == IndexedSeq("A", "B")
            case _                        => false
          }
        )
      },
      test("union types have scalar members, named by the case's simple type name") {
        roundTrip[Int | String](0, "10 00", codecOf(using union)) &&
        roundTrip[Int | String](5, "10 05", codecOf(using union)) &&
        roundTrip[Int | String]("", "0a 00", codecOf(using union)) &&
        roundTrip[Int | String]("ab", "0a 02 61 62", codecOf(using union)) &&
        decodeError("0a 01 ff", "Invalid UTF-8 in string", ".when[java.lang.String]", codecOf(using union)) &&
        assertTrue(
          members(codecOf(using union)) == IndexedSeq(("string", 1), ("int", 2)),
          messageOf(codecOf(using union)).oneofMembers.map(_.tpe) ==
            IndexedSeq(ProtoType.Scalar("string"), ProtoType.Scalar("int32"))
        )
      }
    ),
    suite("Option and Maybe")(
      test("an Option of every primitive type tag is an optional field, written also at zero") {
        roundTrip(zeroOptions, zeroOptionsHex) &&
        roundTrip(
          Options(
            Some(true),
            Some(-1: Byte),
            Some(300: Short),
            Some(150),
            Some(-2L),
            Some(1.0f),
            Some(-1.5),
            Some('z'),
            Some(()),
            Some("s")
          ),
          someOptionsHex
        ) &&
        roundTrip(Options(None, None, None, None, None, None, None, None, None, None), "") &&
        assertTrue(
          messageOf(codecOf[Options]).fields.forall(_.label == FieldLabel.Optional),
          messageOf(codecOf[Options]).fields.map(_.tpe).take(4) ==
            IndexedSeq(
              ProtoType.Scalar("bool"),
              ProtoType.Scalar("int32"),
              ProtoType.Scalar("int32"),
              ProtoType.Scalar("int32")
            ),
          messageOf(codecOf[Options]).fields(8).tpe == ProtoType.Empty,
          codecOf[Option[Int]].kind == CodecKind.Optional,
          codecOf[Option[Int]].fieldLabel == FieldLabel.Optional
        )
      },
      test("a Maybe of every primitive type tag is an optional field, written also at zero") {
        roundTrip(
          Maybes(
            Maybe.present(false),
            Maybe.present(0: Byte),
            Maybe.present(0: Short),
            Maybe.present(0),
            Maybe.present(0L),
            Maybe.present(0.0f),
            Maybe.present(0.0),
            Maybe.present('\u0000'),
            Maybe.present(()),
            Maybe.present("")
          ),
          zeroOptionsHex
        ) &&
        roundTrip(
          Maybes(
            Maybe.present(true),
            Maybe.present(-1: Byte),
            Maybe.present(300: Short),
            Maybe.present(150),
            Maybe.present(-2L),
            Maybe.present(1.0f),
            Maybe.present(-1.5),
            Maybe.present('z'),
            Maybe.present(()),
            Maybe.present("s")
          ),
          someOptionsHex
        ) &&
        roundTrip(
          Maybes(
            Maybe.absent,
            Maybe.absent,
            Maybe.absent,
            Maybe.absent,
            Maybe.absent,
            Maybe.absent,
            Maybe.absent,
            Maybe.absent,
            Maybe.absent,
            Maybe.absent
          ),
          ""
        ) &&
        assertTrue(messageOf(codecOf[Maybes]).fields.forall(_.label == FieldLabel.Optional)) &&
        assertTrue(codecOf[Maybes].decode(Array.emptyByteArray).toOption.get.int.isAbsent)
      },
      test("an element error gets .when[Some] or .when[Present]") {
        decodeError[Options]("40 f0 a2 04", "Expected a char code from 0 to 65535, got 70000", ".char.when[Some]") &&
        decodeError[Maybes]("40 f0 a2 04", "Expected a char code from 0 to 65535, got 70000", ".char.when[Present]") &&
        decodeError[Option[Char]]("08 f0 a2 04", "Expected a char code from 0 to 65535, got 70000", ".when[Some]")
      },
      test("an Option of a message is a message slot, merged and then wrapped") {
        roundTrip(Located(Some(Point(0, 0)), Maybe.absent), "0a 00") &&
        roundTrip(Located(None, Maybe.present(Point(1, 0))), "12 02 08 01") &&
        decodes("0a 02 08 01 0a 02 10 02", Located(Some(Point(1, 2)), Maybe.absent)) &&
        decodeError[Located]("0a 01 08", "Unexpected end of input", ".point.when[Some].x") &&
        decodeError[Located]("12 01 08", "Unexpected end of input", ".label.when[Present].x")
      },
      test("the last occurrence of an optional scalar wins") {
        decodes(
          "20 01 20 00",
          zeroOptions.copy(
            bool = None,
            byte = None,
            short = None,
            long = None,
            float = None,
            double = None,
            char = None,
            unit = None,
            string = None
          )
        )
      }
    ),
    suite("Either")(
      test("Either is a message with oneof value { left = 1; right = 2; }, written also at zero") {
        roundTrip(Left(0): Either[Int, String], "08 00") &&
        roundTrip(Right(""): Either[Int, String], "12 00") &&
        roundTrip(Result(Left("")), "0a 02 0a 00") &&
        roundTrip(Result(Right(0)), "0a 02 10 00") &&
        roundTrip(Result(Right(150)), "0a 03 10 96 01") &&
        assertTrue(
          members(codecOf[Either[Int, String]]) == IndexedSeq(("left", 1), ("right", 2)),
          messageOf(codecOf[Either[Int, String]]).baseName == "EitherIntString",
          messageOf(codecOf[Either[Int, String]]).kind == MessageKind.Oneof,
          codecOf[Either[Int, String]].isRootMessage
        )
      },
      test("the case set last wins, and occurrences of a message member merge") {
        decodes("08 05 12 01 61", Right("a"): Either[Int, String]) &&
        decodes("12 01 61 08 05", Left(5): Either[Int, String]) &&
        decodes("0a 04 0a 02 08 01 0a 04 0a 02 10 02", Pair(Left(Point(1, 2)))) &&
        decodes("0a 04 0a 02 08 01 0a 04 12 02 10 02", Pair(Right(Point(0, 2))))
      },
      test("an error inside a case gets .when[Left] or .when[Right]") {
        decodeError[Either[Char, String]](
          "08 f0 a2 04",
          "Expected a char code from 0 to 65535, got 70000",
          ".when[Left]"
        ) &&
        decodeError[Pair]("0a 03 12 01 08", "Unexpected end of input", ".e.when[Right].x")
      }
    ),
    suite("enums")(
      test("a Scala 3 enum is a proto3 enum; a singleton case is numbered by its own annotation") {
        roundTrip(Color.Red, "") &&
        roundTrip(Color.Green, "08 05") &&
        roundTrip(Color.Blue, "08 02") &&
        assertTrue(
          values(codecOf[Color]) == IndexedSeq(("Red", 0), ("Green", 5), ("Blue", 2)),
          enumOf(codecOf[Color]).baseName == "Color",
          enumOf(codecOf[Color]).key == DefKey(TypeId.of[Color], DefRole.Type),
          codecOf[Color].kind == CodecKind.Enum,
          !codecOf[Color].isRootMessage
        )
      },
      test("a derivation override of the case term beats the annotation") {
        val byDeriver = Schema[Color].derive(
          ProtobufCodecDeriver.withModifier(TypeId.of[Color], "Green", Modifier.config("protobuf.field-id", "7"))
        )
        val byBuilder = Schema[Color]
          .deriving(ProtobufCodecDeriver)
          .modifier(TypeId.of[Color], "Green", Modifier.config("protobuf.field-id", "6"))
          .derive
        roundTrip(Color.Green, "08 07", byDeriver) && roundTrip(Color.Green, "08 06", byBuilder)
      },
      test("sealed-trait case objects are an enum: Cat by default 0, Dog overridden to 9") {
        roundTrip(Pet.Cat: Pet, "") &&
        roundTrip(Pet.Dog: Pet, "08 09") &&
        assertTrue(values(codecOf[Pet]) == IndexedSeq(("Cat", 0), ("Dog", 9)))
      },
      test("nested enumerations are flattened depth-first into one enum") {
        roundTrip(Tone.Red: Tone, "") &&
        roundTrip(Tone.Orange: Tone, "08 01") &&
        roundTrip(Tone.Blue: Tone, "08 02") &&
        roundTrip(Tone.Green: Tone, "08 03") &&
        assertTrue(values(codecOf[Tone]) == IndexedSeq(("Red", 0), ("Orange", 1), ("Blue", 2), ("Green", 3)))
      },
      test("the zero value is the case numbered 0, wherever it is declared") {
        roundTrip(Priority.Normal, "") &&
        roundTrip(Priority.Low, "08 01") &&
        roundTrip(Priority.High, "08 02") &&
        decodes("", Settings(Color.Red, Priority.Normal, Level.Off, Tone.Red)) &&
        roundTrip(Settings(Color.Blue, Priority.Low, Level.Max, Tone.Green), "08 02 10 01 18 e8 07 20 03")
      },
      test("an unknown number fails, also a negative one, with sparse numbers too") {
        decodeError[Color]("08 07", s"Unknown value 7 of enum $Owner.Color", ".") &&
        decodeError[Color]("08 01", s"Unknown value 1 of enum $Owner.Color", ".") &&
        decodeError[Color]("08 ff ff ff ff ff ff ff ff ff 01", s"Unknown value -1 of enum $Owner.Color", ".") &&
        decodeError[Level]("08 05", s"Unknown value 5 of enum $Owner.Level", ".") &&
        decodeError[Level]("08 ff ff ff ff 0f", s"Unknown value -1 of enum $Owner.Level", ".") &&
        decodeError[Settings]("10 07", s"Unknown value 7 of enum $Owner.Priority", ".priority") &&
        roundTrip(Level.Max, "08 e8 07")
      },
      test("a negative number is read from its 10-byte and its 5-byte varint") {
        decodes("08 ff ff ff ff 0f", GoldenVectors.Op.`+`) &&
        decodes("08 80 80 80 80 08", GoldenVectors.Op.`-`) &&
        decodes("08 ff ff ff ff ff ff ff ff ff 01", GoldenVectors.Op.`+`)
      },
      test("a Scala 3 enum with parameters is a oneof, with a singleton case numbered by its annotation") {
        roundTrip(Method.Card("x"), "0a 03 0a 01 78") &&
        roundTrip(Method.Cash, "2a 00") &&
        roundTrip(Method.Transfer("i"), "1a 03 0a 01 69") &&
        assertTrue(members(codecOf[Method]) == IndexedSeq(("card", 1), ("cash", 5), ("transfer", 3)))
      }
    ),
    suite("recursion")(
      test("a recursive variant round trips") {
        roundTrip(Expr.Neg(Expr.Lit(0)): Expr, "12 04 0a 02 0a 00") &&
        roundTrip(Expr.Add(Expr.Lit(1), Expr.Neg(Expr.Neg(Expr.Lit(-1)))): Expr) &&
        roundTrip(Expr.Neg(Expr.Neg(Expr.Neg(Expr.Add(Expr.Lit(2), Expr.Lit(3))))): Expr)
      },
      test("a record that holds itself in an Option round trips") {
        roundTrip(Node(Some(Node(Some(Node(None))))), "0a 02 0a 00") &&
        decodeError[Node]("0a 02 0a 01", "Length 1 exceeds the 0 remaining bytes", ".next.when[Some].next")
      }
    )
  )
}
