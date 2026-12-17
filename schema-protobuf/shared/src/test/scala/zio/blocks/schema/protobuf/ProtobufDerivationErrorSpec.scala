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
import zio.blocks.schema.{Modifier, Schema, SchemaBaseSpec}
import zio.blocks.schema.protobuf.ProtobufTestUtils._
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

  /** Deriving `schema` with `ProtobufFormat` throws an `IllegalArgumentException` with exactly `message`. */
  private[this] def fails[A](message: String)(implicit schema: Schema[A]): ZIO[Any, Nothing, TestResult] =
    ZIO.attempt(schema.derive(ProtobufFormat)).flip.orDieWith(_ => new AssertionError("derivation did not fail")).map {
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
    )
  )
}
