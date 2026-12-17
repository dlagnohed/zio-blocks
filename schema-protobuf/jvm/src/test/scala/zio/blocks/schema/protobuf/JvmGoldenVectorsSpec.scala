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

import com.google.protobuf.{DoubleValue, DynamicMessage, FloatValue}
import zio.ZIO
import zio.blocks.schema.SchemaBaseSpec
import zio.blocks.schema.protobuf.ProtobufTestUtils._
import zio.test._

/**
 * The golden vectors of NaNs with a payload, which only the JVM keeps (design
 * 4.2): Scala.js turns every NaN into the canonical one (`JsFloatSpec`), so
 * the shared `GoldenVectors` hold only the canonical NaN.
 */
object JvmGoldenVectorsSpec extends SchemaBaseSpec {
  private[this] val floatNaN  = java.lang.Float.intBitsToFloat(0x7fc00001)
  private[this] val doubleNaN = java.lang.Double.longBitsToDouble(0x7ff8000000000001L)

  private[this] final val floatHex  = "0d 01 00 c0 7f"
  private[this] final val doubleHex = "09 01 00 00 00 00 00 f8 7f"

  /** protobuf-java parses `hex` on protoc's descriptor of `codec`'s file and writes the same bytes back. */
  private[this] def reserialized(codec: ProtobufCodec[?], hex: String): String = {
    val root = Protoc.rootMessage(codec.protoFile("interop.v1"))
    toHex(DynamicMessage.parseFrom(root, fromHex(hex)).toByteArray)
  }

  def spec: Spec[TestEnvironment, Any] = suite("JvmGoldenVectorsSpec")(
    test("Float.intBitsToFloat(0x7fc00001) as a root is 0d 01 00 c0 7f, and decoding keeps its bits") {
      val codec = codecOf[Float]
      roundTrip(floatNaN, floatHex, codec) &&
      assertTrue(codec.decode(fromHex(floatHex)).map(floatBits) == Right(0x7fc00001))
    },
    test("Double.longBitsToDouble(0x7ff8000000000001L) as a root is 09 01 00 00 00 00 00 f8 7f, and decoding keeps its bits") {
      val codec = codecOf[Double]
      roundTrip(doubleNaN, doubleHex, codec) &&
      assertTrue(codec.decode(fromHex(doubleHex)).map(doubleBits) == Right(0x7ff8000000000001L))
    },
    test("protobuf-java keeps the Float payload and writes the same bytes") {
      ZIO.attemptBlocking {
        val google = FloatValue.parseFrom(fromHex(floatHex))
        assertTrue(
          floatBits(google.getValue) == 0x7fc00001,
          toHex(google.toByteArray) == floatHex,
          reserialized(codecOf[Float], floatHex) == floatHex
        )
      }
    },
    test("protobuf-java keeps the Double payload and writes the same bytes") {
      ZIO.attemptBlocking {
        val google = DoubleValue.parseFrom(fromHex(doubleHex))
        assertTrue(
          doubleBits(google.getValue) == 0x7ff8000000000001L,
          toHex(google.toByteArray) == doubleHex,
          reserialized(codecOf[Double], doubleHex) == doubleHex
        )
      }
    }
  )
}
