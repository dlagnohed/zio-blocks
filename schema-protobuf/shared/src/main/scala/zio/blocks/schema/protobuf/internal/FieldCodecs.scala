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

import zio.blocks.schema.protobuf.ProtobufCodec

/**
 * A codec of a value that is zero or more field records on the wire: an
 * optional, a repeated field or a map. `writeField` writes all of its records,
 * each behind `tagBytes`, the tag of the field number with `writeWireType`.
 * Decoding accumulates the records of a field in a state, which the message
 * loop keeps in an extra object register: before the first record it calls
 * `begin`, for each record `accept`, which reads the record whose tag had
 * `wireType` and returns the new state, and after the last tag `end`, which
 * turns the state into the value. `end(null)` gives the absent value.
 */
private[protobuf] abstract class FieldCodec[A] extends ProtobufCodec[A] {

  /** The wire type of the records that `writeField` writes. */
  def writeWireType: Int

  /** Whether a record of this field may have `wireType`. */
  def accepts(wireType: Int): Boolean

  def writeField(x: A, tagBytes: Array[Byte], out: ProtobufWriter): Unit

  def begin(): AnyRef

  def accept(state: AnyRef, wireType: Int, in: ProtobufReader): AnyRef

  def end(state: AnyRef): A

  private[protobuf] def absentRule: Int = Absent.End
}
