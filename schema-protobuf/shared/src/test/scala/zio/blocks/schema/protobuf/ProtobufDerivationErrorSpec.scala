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

import zio.ZIO
import zio.blocks.maybe.Maybe
import zio.blocks.schema.{Modifier, Reflect, Schema, SchemaBaseSpec}
import zio.blocks.schema.binding.{Binding, Discriminator, Matchers}
import zio.blocks.schema.derive.Deriver
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.blocks.typeid.TypeId
import zio.test._

object ProtobufDerivationErrorSpec extends SchemaBaseSpec {
  private[this] final val Owner = "zio.blocks.schema.protobuf.ProtobufDerivationErrorSpec"

  case class NotAnInteger(@Modifier.config("protobuf.field-id", "abc") id: Int)
  object NotAnInteger {
    implicit val schema: Schema[NotAnInteger] = Schema.derived
  }

  case class Decimal(@Modifier.config("protobuf.field-id", "5.0") id: Int)
  object Decimal {
    implicit val schema: Schema[Decimal] = Schema.derived
  }

  case class Overflow(@Modifier.config("protobuf.field-id", "2147483648") id: Int)
  object Overflow {
    implicit val schema: Schema[Overflow] = Schema.derived
  }

  case class Zero(@Modifier.config("protobuf.field-id", "0") id: Int)
  object Zero {
    implicit val schema: Schema[Zero] = Schema.derived
  }

  case class Negative(@Modifier.config("protobuf.field-id", "-1") id: Int)
  object Negative {
    implicit val schema: Schema[Negative] = Schema.derived
  }

  case class TooLarge(@Modifier.config("protobuf.field-id", "536870912") id: Int)
  object TooLarge {
    implicit val schema: Schema[TooLarge] = Schema.derived
  }

  case class Reserved(@Modifier.config("protobuf.field-id", "19500") id: Int)
  object Reserved {
    implicit val schema: Schema[Reserved] = Schema.derived
  }

  case class ReservedFirst(@Modifier.config("protobuf.field-id", "19000") id: Int)
  object ReservedFirst {
    implicit val schema: Schema[ReservedFirst] = Schema.derived
  }

  case class ReservedLast(@Modifier.config("protobuf.field-id", "19999") id: Int)
  object ReservedLast {
    implicit val schema: Schema[ReservedLast] = Schema.derived
  }

  case class Limits(
    @Modifier.config("protobuf.field-id", "+1") a: Int,
    @Modifier.config("protobuf.field-id", "18999") b: Int,
    @Modifier.config("protobuf.field-id", "20000") c: Int,
    @Modifier.config("protobuf.field-id", "536870911") d: Int
  )
  object Limits {
    implicit val schema: Schema[Limits] = Schema.derived
  }

  case class Duplicate(a: Int, @Modifier.config("protobuf.field-id", "1") b: Int)
  object Duplicate {
    implicit val schema: Schema[Duplicate] = Schema.derived
  }

  case class DuplicateLater(a: Int, b: Int, @Modifier.config("protobuf.field-id", "2") c: Int, d: Int)
  object DuplicateLater {
    implicit val schema: Schema[DuplicateLater] = Schema.derived
  }

  case class ParseBeforeDuplicates(
    a: Int,
    @Modifier.config("protobuf.field-id", "1") b: Int,
    @Modifier.config("protobuf.field-id", "abc") c: Int
  )
  object ParseBeforeDuplicates {
    implicit val schema: Schema[ParseBeforeDuplicates] = Schema.derived
  }

  case class RangeBeforeDuplicates(
    a: Int,
    @Modifier.config("protobuf.field-id", "1") b: Int,
    @Modifier.config("protobuf.field-id", "19000") c: Int
  )
  object RangeBeforeDuplicates {
    implicit val schema: Schema[RangeBeforeDuplicates] = Schema.derived
  }

  case class RangeInOrder(
    @Modifier.config("protobuf.field-id", "0") a: Int,
    @Modifier.config("protobuf.field-id", "abc") b: Int
  )
  object RangeInOrder {
    implicit val schema: Schema[RangeInOrder] = Schema.derived
  }

  case class ParseInOrder(
    @Modifier.config("protobuf.field-id", "abc") a: Int,
    @Modifier.config("protobuf.field-id", "0") b: Int
  )
  object ParseInOrder {
    implicit val schema: Schema[ParseInOrder] = Schema.derived
  }

  case class Parent(name: String, child: NotAnInteger)
  object Parent {
    implicit val schema: Schema[Parent] = Schema.derived
  }

  sealed trait CaseNotAnInteger
  object CaseNotAnInteger {
    @Modifier.config("protobuf.field-id", "abc") case class Email(address: String) extends CaseNotAnInteger
    case class Phone(number: String)                                               extends CaseNotAnInteger

    implicit val schema: Schema[CaseNotAnInteger] = Schema.derived
  }

  sealed trait CaseZero
  object CaseZero {
    @Modifier.config("protobuf.field-id", "0") case class Email(address: String) extends CaseZero

    implicit val schema: Schema[CaseZero] = Schema.derived
  }

  sealed trait CaseTooLarge
  object CaseTooLarge {
    @Modifier.config("protobuf.field-id", "536870912") case class Email(address: String) extends CaseTooLarge

    implicit val schema: Schema[CaseTooLarge] = Schema.derived
  }

  sealed trait CaseReserved
  object CaseReserved {
    @Modifier.config("protobuf.field-id", "19500") case class Email(address: String) extends CaseReserved

    implicit val schema: Schema[CaseReserved] = Schema.derived
  }

  sealed trait CaseDuplicate
  object CaseDuplicate {
    case class A(x: Int)                                           extends CaseDuplicate
    @Modifier.config("protobuf.field-id", "1") case class B(y: Int) extends CaseDuplicate

    implicit val schema: Schema[CaseDuplicate] = Schema.derived
  }

  sealed trait CaseParseBeforeDuplicates
  object CaseParseBeforeDuplicates {
    case class A(x: Int)                                             extends CaseParseBeforeDuplicates
    @Modifier.config("protobuf.field-id", "1") case class B(y: Int)   extends CaseParseBeforeDuplicates
    @Modifier.config("protobuf.field-id", "abc") case class C(z: Int) extends CaseParseBeforeDuplicates

    implicit val schema: Schema[CaseParseBeforeDuplicates] = Schema.derived
  }

  sealed trait CaseInOrder
  object CaseInOrder {
    @Modifier.config("protobuf.field-id", "0") case class A(x: Int)   extends CaseInOrder
    @Modifier.config("protobuf.field-id", "abc") case class B(y: Int) extends CaseInOrder

    implicit val schema: Schema[CaseInOrder] = Schema.derived
  }

  enum EnumNotAnInteger derives Schema {
    @Modifier.config("protobuf.field-id", "abc") case Red
    case Blue
  }

  enum EnumDuplicate derives Schema {
    @Modifier.config("protobuf.field-id", "2") case Red
    case Green
    case Blue
  }

  enum EnumWithoutZero derives Schema {
    @Modifier.config("protobuf.field-id", "1") case Active
    @Modifier.config("protobuf.field-id", "2") case Inactive
  }

  enum EnumParseBeforeDuplicates derives Schema {
    case Red
    @Modifier.config("protobuf.field-id", "0") case Green
    @Modifier.config("protobuf.field-id", "abc") case Blue
  }

  sealed trait NoCases
  object NoCases {
    implicit val schema: Schema[NoCases] = new Schema(
      new Reflect.Variant[Binding, NoCases](
        Vector.empty,
        TypeId.of[NoCases],
        Binding.Variant(
          new Discriminator[NoCases] {
            def discriminate(a: NoCases): Int = 0
          },
          Matchers[NoCases]()
        )
      )
    )
  }

  sealed trait EnumIntermediate
  object EnumIntermediate {
    @Modifier.config("protobuf.field-id", "3") sealed trait Warm extends EnumIntermediate
    case object Red                                               extends Warm
    case object Blue                                              extends EnumIntermediate

    implicit val schema: Schema[EnumIntermediate] = Schema.derived
  }

  sealed trait EnumNested
  object EnumNested {
    sealed trait Warm    extends EnumNested
    case object Red      extends Warm
    case object Orange   extends Warm
    case object Blue     extends EnumNested

    implicit val schema: Schema[EnumNested] = Schema.derived
  }

  sealed trait EnumNestedLeaf
  object EnumNestedLeaf {
    sealed trait Warm                                                extends EnumNestedLeaf
    case object Red                                                  extends Warm
    @Modifier.config("protobuf.field-id", "abc") case object Orange extends Warm
    case object Blue                                                 extends EnumNestedLeaf

    implicit val schema: Schema[EnumNestedLeaf] = Schema.derived
  }

  sealed trait EnumIntermediatesFirst
  object EnumIntermediatesFirst {
    @Modifier.config("protobuf.field-id", "abc") case object Red extends EnumIntermediatesFirst
    @Modifier.config("protobuf.field-id", "3") sealed trait Warm  extends EnumIntermediatesFirst
    case object Orange                                            extends Warm

    implicit val schema: Schema[EnumIntermediatesFirst] = Schema.derived
  }

  case class HoldsInvalidCase(payload: CaseDuplicate)
  object HoldsInvalidCase {
    implicit val schema: Schema[HoldsInvalidCase] = Schema.derived
  }

  // The schema macro gives the enum's own Modifier.Term annotations to the term of every singleton
  // case (design Appendix A, entry 1: case terms read `sTpe.typeSymbol.annotations`, and the type
  // symbol of a singleton enum case is the enum class), and the term comes first (5.1). So a key on
  // the enum type numbers both cases 3. When the macro is fixed, this test fails, and the warning on
  // the docs page goes with it.
  @Modifier.config("protobuf.field-id", "3") enum Shade derives Schema {
    case Light
    case Dark
  }

  /** Deriving `schema` with `ProtobufFormat` throws an `IllegalArgumentException` with exactly `message`. */
  private[this] def fails[A](message: String)(implicit schema: Schema[A]): ZIO[Any, Nothing, TestResult] =
    failsWith(ProtobufCodecDeriver, message)

  /** Deriving `schema` with `deriver` throws an `IllegalArgumentException` with exactly `message`. */
  private[this] def failsWith[A](deriver: Deriver[ProtobufCodec], message: String)(implicit
    schema: Schema[A]
  ): ZIO[Any, Nothing, TestResult] =
    ZIO.attempt(schema.derive(deriver)).flip.orDieWith(_ => new AssertionError("derivation did not fail")).map {
      error => assertTrue(error.isInstanceOf[IllegalArgumentException], error.getMessage == message)
    }

  def spec: Spec[TestEnvironment, Any] = suite("ProtobufDerivationErrorSpec")(
    suite("field numbers")(
      test("a value that is not an integer") {
        for {
          letters  <- fails[NotAnInteger](s"""Invalid protobuf.field-id "abc" on field id of $Owner.NotAnInteger: expected an integer""")
          decimal  <- fails[Decimal](s"""Invalid protobuf.field-id "5.0" on field id of $Owner.Decimal: expected an integer""")
          overflow <- fails[Overflow](
                        s"""Invalid protobuf.field-id "2147483648" on field id of $Owner.Overflow: expected an integer"""
                      )
        } yield letters && decimal && overflow
      },
      test("a number out of range") {
        val range = "is out of range: message field numbers go from 1 to 536870911"
        for {
          zero     <- fails[Zero](s"protobuf.field-id 0 on field id of $Owner.Zero $range")
          negative <- fails[Negative](s"protobuf.field-id -1 on field id of $Owner.Negative $range")
          large    <- fails[TooLarge](s"protobuf.field-id 536870912 on field id of $Owner.TooLarge $range")
        } yield zero && negative && large
      },
      test("a number in the reserved range") {
        val reserved = "is in the range 19000 to 19999, which Protobuf reserves"
        for {
          middle <- fails[Reserved](s"protobuf.field-id 19500 on field id of $Owner.Reserved $reserved")
          first  <- fails[ReservedFirst](s"protobuf.field-id 19000 on field id of $Owner.ReservedFirst $reserved")
          last   <- fails[ReservedLast](s"protobuf.field-id 19999 on field id of $Owner.ReservedLast $reserved")
        } yield middle && first && last
      },
      test("the numbers next to the limits are valid") {
        roundTrip(Limits(1, 2, 3, 4), "08 01 b8 a3 09 02 80 e2 09 03 f8 ff ff ff 0f 04")
      },
      test("two fields with one number, naming the earlier field first") {
        for {
          first <- fails[Duplicate](s"Fields a and b of $Owner.Duplicate both have the number 1")
          later <- fails[DuplicateLater](s"Fields b and c of $Owner.DuplicateLater both have the number 2")
        } yield first && later
      },
      test("every key is parsed and range-checked before duplicates are checked") {
        for {
          parse <- fails[ParseBeforeDuplicates](
                     s"""Invalid protobuf.field-id "abc" on field c of $Owner.ParseBeforeDuplicates: expected an integer"""
                   )
          range <- fails[RangeBeforeDuplicates](
                     s"protobuf.field-id 19000 on field c of $Owner.RangeBeforeDuplicates is in the range 19000 to 19999, which Protobuf reserves"
                   )
        } yield parse && range
      },
      test("fields are checked in declaration order, each parsed and then range-checked") {
        for {
          range <- fails[RangeInOrder](
                     s"protobuf.field-id 0 on field a of $Owner.RangeInOrder is out of range: message field numbers go from 1 to 536870911"
                   )
          parse <- fails[ParseInOrder](
                     s"""Invalid protobuf.field-id "abc" on field a of $Owner.ParseInOrder: expected an integer"""
                   )
        } yield range && parse
      },
      test("an invalid nested record fails the derivation of its parent") {
        fails[Parent](s"""Invalid protobuf.field-id "abc" on field id of $Owner.NotAnInteger: expected an integer""")
      },
      test("the error also surfaces from DerivationBuilder#derive and Schema#getInstance") {
        for {
          built    <- ZIO.attempt(Zero.schema.deriving(ProtobufCodecDeriver).derive).flip
          instance <- ZIO.attempt(Zero.schema.getInstance(ProtobufFormat)).flip
        } yield assertTrue(
          built.isInstanceOf[IllegalArgumentException],
          built.getMessage == instance.getMessage,
          instance.getMessage ==
            s"protobuf.field-id 0 on field id of $Owner.Zero is out of range: message field numbers go from 1 to 536870911"
        )
      }
    ),
    suite("oneof case numbers")(
      test("a value that is not an integer") {
        fails[CaseNotAnInteger](
          s"""Invalid protobuf.field-id "abc" on case Email of $Owner.CaseNotAnInteger: expected an integer"""
        )
      },
      test("a number out of range") {
        val range = "is out of range: message field numbers go from 1 to 536870911"
        for {
          zero  <- fails[CaseZero](s"protobuf.field-id 0 on case Email of $Owner.CaseZero $range")
          large <- fails[CaseTooLarge](s"protobuf.field-id 536870912 on case Email of $Owner.CaseTooLarge $range")
        } yield zero && large
      },
      test("a number in the reserved range") {
        fails[CaseReserved](
          s"protobuf.field-id 19500 on case Email of $Owner.CaseReserved is in the range 19000 to 19999, which Protobuf reserves"
        )
      },
      test("two cases with one number, naming the earlier case first") {
        fails[CaseDuplicate](s"Cases A and B of $Owner.CaseDuplicate both have the number 1")
      },
      test("every key is parsed and range-checked in declaration order before duplicates are checked") {
        for {
          parse <- fails[CaseParseBeforeDuplicates](
                     s"""Invalid protobuf.field-id "abc" on case C of $Owner.CaseParseBeforeDuplicates: expected an integer"""
                   )
          order <- fails[CaseInOrder](
                     s"protobuf.field-id 0 on case A of $Owner.CaseInOrder is out of range: message field numbers go from 1 to 536870911"
                   )
        } yield parse && order
      },
      test("a derivation override of a case term is checked like an annotation") {
        failsWith[CaseDuplicate](
          ProtobufCodecDeriver.withModifier(TypeId.of[CaseDuplicate], "B", Modifier.config("protobuf.field-id", "-3")),
          s"protobuf.field-id -3 on case B of $Owner.CaseDuplicate is out of range: message field numbers go from 1 to 536870911"
        )
      },
      test("an invalid variant fails the derivation of the record that holds it") {
        fails[HoldsInvalidCase](s"Cases A and B of $Owner.CaseDuplicate both have the number 1")
      }
    ),
    suite("enum case numbers")(
      test("a value that is not an integer") {
        fails[EnumNotAnInteger](
          s"""Invalid protobuf.field-id "abc" on case Red of enum $Owner.EnumNotAnInteger: expected an integer"""
        )
      },
      test("two cases with one number, naming the earlier case first, checked before the missing 0") {
        fails[EnumDuplicate](s"Cases Red and Blue of enum $Owner.EnumDuplicate both have the number 2")
      },
      test("an enum without a case numbered 0") {
        fails[EnumWithoutZero](s"Enum $Owner.EnumWithoutZero has no case numbered 0, which proto3 requires")
      },
      test("an enum with no cases") {
        fails[NoCases](s"Enum $Owner.NoCases has no case numbered 0, which proto3 requires")
      },
      test("a key on an intermediate case of a flattened enumeration, by annotation or by term override") {
        val message = (owner: String) =>
          s"protobuf.field-id on case Warm of enum $owner is not allowed: Warm is a nested enumeration, so number its cases instead"
        for {
          annotated <- fails[EnumIntermediate](message(s"$Owner.EnumIntermediate"))
          term      <- failsWith[EnumNested](
                         ProtobufCodecDeriver.withModifier(TypeId.of[EnumNested], "Warm", Modifier.config("protobuf.field-id", "1")),
                         message(s"$Owner.EnumNested")
                       )
        } yield annotated && term
      },
      test("a leaf of a nested enumeration is named with the outer enum") {
        fails[EnumNestedLeaf](
          s"""Invalid protobuf.field-id "abc" on case Orange of enum $Owner.EnumNestedLeaf: expected an integer"""
        )
      },
      test("intermediate cases are checked before the leaves, and every leaf is parsed before duplicates") {
        for {
          intermediate <- fails[EnumIntermediatesFirst](
                            s"protobuf.field-id on case Warm of enum $Owner.EnumIntermediatesFirst is not allowed: Warm is a nested enumeration, so number its cases instead"
                          )
          parse <- fails[EnumParseBeforeDuplicates](
                     s"""Invalid protobuf.field-id "abc" on case Blue of enum $Owner.EnumParseBeforeDuplicates: expected an integer"""
                   )
        } yield intermediate && parse
      },
      test("a key on a Scala 3 enum type numbers every singleton case alike, so two cases collide") {
        fails[Shade](s"Cases Light and Dark of enum $Owner.Shade both have the number 3")
      }
    ),
    suite("built-in variants")(
      test("Option, Maybe and Either cases ignore the key") {
        val bad   = Modifier.config("protobuf.field-id", "abc")
        val maybe = Schema[Maybe[Int]].reflect.typeId
        val option = Schema[Option[Int]].derive(
          ProtobufCodecDeriver
            .withModifier(Schema[Option[Int]].reflect.typeId, "None", bad)
            .withModifier(Schema[Option[Int]].reflect.typeId, "Some", bad)
        )
        val maybeCodec = Schema[Maybe[Int]].derive(
          ProtobufCodecDeriver.withModifier(maybe, "Absent", bad).withModifier(maybe, "Present", bad)
        )
        val either = Schema[Either[Int, String]].derive(
          ProtobufCodecDeriver
            .withModifier(Schema[Either[Int, String]].reflect.typeId, "Left", bad)
            .withModifier(Schema[Either[Int, String]].reflect.typeId, "Right", bad)
        )
        roundTrip(Some(1): Option[Int], "08 01", option) &&
        roundTrip(Maybe.present(1), "08 01", maybeCodec) &&
        roundTrip(Right("a"): Either[Int, String], "12 01 61", either)
      }
    )
  )
}
