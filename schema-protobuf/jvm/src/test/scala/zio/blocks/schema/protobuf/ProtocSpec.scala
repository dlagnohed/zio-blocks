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
import zio.blocks.schema.SchemaBaseSpec
import zio.test._

object ProtocSpec extends SchemaBaseSpec {
  private[this] val valid =
    """syntax = "proto3";
      |
      |package shop.v1;
      |
      |import "google/protobuf/timestamp.proto";
      |
      |message Order {
      |  int64 id = 1;
      |  .google.protobuf.Timestamp placed = 2;
      |}
      |""".stripMargin

  private[this] val unusedImport =
    """syntax = "proto3";
      |
      |package shop.v1;
      |
      |import "google/protobuf/empty.proto";
      |
      |message Unused {
      |  int32 id = 1;
      |}
      |""".stripMargin

  private[this] val reservedNumber =
    """syntax = "proto3";
      |
      |package shop.v1;
      |
      |message Reserved {
      |  int32 id = 19000;
      |}
      |""".stripMargin

  /**
   * protoc compiles `codec.protoFile(packageName)` under `--fatal_warnings`
   * with exit code 0 and an empty log, and protobuf-java builds its descriptor
   * (`Protoc.compile` fails the test otherwise).
   */
  private[this] def compiles(name: String, codec: ProtobufCodec[?], packageName: String): Spec[Any, Throwable] =
    test(name) {
      ZIO.attemptBlocking(Protoc.compile(codec.protoFile(packageName))).map { file =>
        assertTrue(file.getName == "generated.proto", file.getPackage == packageName)
      }
    }

  def spec: Spec[TestEnvironment, Any] = suite("ProtocSpec")(
    suite("every ProtoFileGoldens entry compiles")(
      ProtoFileGoldens.all.map(golden => compiles(golden.name, golden.codec, golden.packageName))*
    ),
    suite("every GoldenVectors codec's file compiles")(
      GoldenVectors.all.map(vector => compiles(vector.name, vector.codec, "vectors.v1"))*
    ),
    suite("the Protoc helper")(
      test("compiles a valid file and returns protobuf-java's descriptors, once per text") {
        for {
          first  <- ZIO.attemptBlocking(Protoc.compile(valid))
          second <- ZIO.attemptBlocking(Protoc.compile(valid))
          root   <- ZIO.attemptBlocking(Protoc.rootMessage(valid))
        } yield assertTrue(
          first eq second,
          first.getName == "generated.proto",
          root.getFullName == "shop.v1.Order",
          root.findFieldByNumber(2).getName == "placed",
          root.findFieldByNumber(2).getMessageType.getFullName == "google.protobuf.Timestamp"
        )
      },
      test("fails on a warning, so it passes --fatal_warnings") {
        ZIO.attemptBlocking(Protoc.compile(unusedImport)).flip.map { error =>
          assertTrue(
            error.isInstanceOf[AssertionError],
            error.getMessage ==
              """|protoc rejected the generated file:
                 |src/generated.proto:5:1: warning: Import google/protobuf/empty.proto is unused.
                 |
                 |   1 | syntax = "proto3";
                 |   2 |
                 |   3 | package shop.v1;
                 |   4 |
                 |   5 | import "google/protobuf/empty.proto";
                 |   6 |
                 |   7 | message Unused {
                 |   8 |   int32 id = 1;
                 |   9 | }""".stripMargin
          )
        }
      },
      test("fails on an error, so it reads protoc's exit code") {
        ZIO.attemptBlocking(Protoc.compile(reservedNumber)).flip.map { error =>
          assertTrue(
            error.isInstanceOf[AssertionError],
            error.getMessage ==
              """|protoc rejected the generated file:
                 |src/generated.proto: Field numbers 19000 through 19999 are reserved for the protocol buffer library implementation.
                 |
                 |   1 | syntax = "proto3";
                 |   2 |
                 |   3 | package shop.v1;
                 |   4 |
                 |   5 | message Reserved {
                 |   6 |   int32 id = 19000;
                 |   7 | }""".stripMargin
          )
        }
      }
    )
  )
}
