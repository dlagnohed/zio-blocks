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

import zio.blocks.schema.{Schema, SchemaBaseSpec}
import zio.blocks.schema.protobuf.ProtoFileGoldens.Golden
import zio.test._
import java.time.Instant
import scala.util.Try

object ProtoFileSpec extends SchemaBaseSpec {
  case class Parcel(id: Long, tags: List[String], shippedAt: Instant)
  object Parcel {
    implicit val schema: Schema[Parcel] = Schema.derived
  }

  private[this] val parcel: ProtobufCodec[Parcel] = Schema[Parcel].derive(ProtobufFormat)

  private[this] def check(golden: Golden): Spec[Any, Nothing] =
    test(golden.name)(assertTrue(golden.codec.protoFile(golden.packageName) == golden.expected))

  /**
   * `protoFile(packageName)` throws an `IllegalArgumentException` with exactly
   * `message`.
   */
  private[this] def rejects(packageName: String, message: String): TestResult = {
    val error = Try(parcel.protoFile(packageName)).failed.toOption
    assertTrue(
      error.map(_.getClass) == Some(classOf[IllegalArgumentException]),
      error.map(_.getMessage) == Some(message)
    )
  }

  private[this] def invalid(packageName: String): String =
    "Invalid proto package name \"" + packageName + "\": expected identifiers separated by dots"

  private[this] def inside(packageName: String): String =
    s"The proto package $packageName is inside google.protobuf, which belongs to Google's well-known types"

  def spec: Spec[TestEnvironment, Any] = suite("ProtoFileSpec")(
    suite("shapes")(ProtoFileGoldens.shapes.map(check(_))*),
    suite("root wrappers")(ProtoFileGoldens.rootWrappers.map(check(_))*),
    suite("deduplication")(ProtoFileGoldens.deduplication.map(check(_))*),
    suite("imports")(ProtoFileGoldens.imports.map(check(_))*),
    suite("naming")(ProtoFileGoldens.naming.map(check(_))*),
    suite("map entries")(ProtoFileGoldens.mapEntries.map(check(_))*),
    suite("packages")(ProtoFileGoldens.packages.map(check(_))*),
    suite("package names")(
      test("a segment must start with a letter or _ and hold only letters, digits and _") {
        rejects("shop..v1", invalid("shop..v1")) &&
        rejects("1shop", invalid("1shop")) &&
        rejects("shop.", invalid("shop.")) &&
        rejects(".shop", invalid(".shop")) &&
        rejects("shop-v1", invalid("shop-v1"))
      },
      test("google.protobuf belongs to Google's well-known types") {
        rejects("google.protobuf", "The proto package google.protobuf belongs to Google's well-known types")
      },
      test("a package inside google.protobuf is rejected too (review NIT 1)") {
        rejects("google.protobuf.Timestamp", inside("google.protobuf.Timestamp")) &&
        rejects("google.protobuf.v1", inside("google.protobuf.v1"))
      }
    ),
    test("names are unique") {
      val names = ProtoFileGoldens.all.map(_.name)
      assertTrue(names.distinct == names)
    },
    test("a codec renders the same text on every call") {
      val codec = ProtoFileGoldens.all.head.codec
      assertTrue(codec.protoFile("shop.v1") == codec.protoFile("shop.v1"))
    },
    test("the Scaladoc example gives the result it shows") {
      assertTrue(
        parcel.protoFile("shipping.v1") ==
          """|syntax = "proto3";
             |
             |package shipping.v1;
             |
             |import "google/protobuf/timestamp.proto";
             |
             |message Parcel {
             |  int64 id = 1;
             |  repeated string tags = 2;
             |  .google.protobuf.Timestamp shipped_at = 3;
             |}
             |""".stripMargin
      )
    }
  )
}
