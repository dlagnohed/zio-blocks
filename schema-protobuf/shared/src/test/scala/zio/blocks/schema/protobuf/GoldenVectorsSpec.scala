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

import zio.blocks.schema.SchemaBaseSpec
import zio.blocks.schema.protobuf.GoldenVectors.GoldenVector
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.test._

object GoldenVectorsSpec extends SchemaBaseSpec {
  private[this] def check[A](vector: GoldenVector[A]): Spec[Any, Nothing] =
    test(vector.name)(roundTrip(vector.value, vector.hex, vector.decoded, vector.codec))

  def spec: Spec[TestEnvironment, Any] = suite("GoldenVectorsSpec")(
    suite("primitives")(GoldenVectors.primitives.map(check(_))*),
    suite("records")(GoldenVectors.records.map(check(_))*),
    suite("integer encodings")(GoldenVectors.integerEncodings.map(check(_))*),
    suite("integer roots")(GoldenVectors.integerRoots.map(check(_))*),
    suite("options")(GoldenVectors.options.map(check(_))*),
    suite("collections")(GoldenVectors.collections.map(check(_))*),
    suite("maps")(GoldenVectors.maps.map(check(_))*),
    suite("enums")(GoldenVectors.enums.map(check(_))*),
    suite("wrappers")(GoldenVectors.wrappers.map(check(_))*),
    suite("recursion")(GoldenVectors.recursion.map(check(_))*),
    suite("oneofs")(GoldenVectors.oneofs.map(check(_))*),
    suite("integer elements")(GoldenVectors.integerElements.map(check(_))*),
    suite("integer keys")(GoldenVectors.integerKeys.map(check(_))*),
    suite("dynamic values")(GoldenVectors.dynamicValues.map(check(_))*),
    test("names are unique") {
      val names = GoldenVectors.all.map(_.name)
      assertTrue(names.distinct == names)
    }
  )
}
