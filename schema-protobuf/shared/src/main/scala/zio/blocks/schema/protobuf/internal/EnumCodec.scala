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

package zio.blocks.schema.protobuf.internal

import zio.blocks.schema.binding.Discriminator
import zio.blocks.typeid.TypeId

/**
 * Finds the leaf of a value of an enumeration: the index of its case in the
 * enumeration flattened depth-first. Case `i` of this level is the leaf
 * `leaf(i)`, or the nested enumeration `nested(i)` when that is not `null`.
 */
private[protobuf] final class EnumTree(
  private val discriminator: Discriminator[Any],
  private val leaf: Array[Int],
  private val nested: Array[EnumTree]
) {
  def leafOf(x: Any): Int = {
    var node = this
    var idx  = discriminator.discriminate(x)
    while (node.nested(idx) ne null) {
      node = node.nested(idx)
      idx = node.discriminator.discriminate(x)
    }
    node.leaf(idx)
  }
}

/**
 * An enumeration as a proto3 `enum` (4.7): its cases flattened depth-first into
 * leaves, with the value and the number of each leaf in `values` and `numbers`.
 * A value is written as the `int32` varint of its number, so a negative number
 * takes 10 bytes, as protobuf-java's `writeEnum` writes it; decoding reads it
 * with `readVarint32`, which also accepts the 5-byte form, and fails on a
 * number that no case has, because Scala enumerations are closed. The zero
 * value is the case numbered 0, which validation guarantees.
 */
private[protobuf] final class EnumCodec[A](
  private[protobuf] val typeId: TypeId[?],
  tree: EnumTree,
  values: Array[AnyRef],
  numbers: Array[Int],
  definition: EnumDef
) extends SingularCodec[A] {
  private[this] val unknown = s" of enum ${typeId.fullName}"
  private[this] val direct  = {
    val max = numbers.max
    if (numbers.min >= 0 && max <= 2 * numbers.length + 16) {
      val table = new Array[AnyRef](max + 1)
      var idx   = 0
      while (idx < numbers.length) {
        table(numbers(idx)) = values(idx)
        idx += 1
      }
      table
    } else null
  }
  private[this] val byNumber =
    if (direct ne null) null
    else {
      val map = new java.util.HashMap[Integer, AnyRef]
      var idx = 0
      while (idx < numbers.length) {
        map.put(numbers(idx), values(idx))
        idx += 1
      }
      map
    }

  def wireType: Int = WireType.VARINT

  def packable: Boolean = true

  def hasZero: Boolean = true

  val zeroValue: A = values(numbers.indexOf(0)).asInstanceOf[A]

  def isZero(x: A): Boolean = numbers(tree.leafOf(x)) == 0

  def readValue(in: ProtobufReader): A = {
    val number = in.readVarint32()
    val value  =
      if (direct ne null) {
        if (number >= 0 && number < direct.length) direct(number)
        else null
      } else byNumber.get(number)
    if (value eq null) ProtobufReader.error(s"Unknown value $number$unknown")
    value.asInstanceOf[A]
  }

  def writeValue(x: A, out: ProtobufWriter): Unit = out.writeInt32(numbers(tree.leafOf(x)))

  private[protobuf] def kind: Int = CodecKind.Enum

  private[protobuf] val descriptor: ProtoType = ProtoType.EnumRef(definition)
}
