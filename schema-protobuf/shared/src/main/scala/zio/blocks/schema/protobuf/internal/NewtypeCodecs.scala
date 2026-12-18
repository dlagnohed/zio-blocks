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

import zio.blocks.schema.DynamicOptic
import zio.blocks.schema.protobuf.ProtobufCodec
import zio.blocks.typeid.TypeId
import scala.util.control.NonFatal

/**
 * The codecs of a `Reflect.Wrapper`, such as a newtype or a schema made with
 * `Schema#transform` (4.9). They are transparent: each has the kind, wire type,
 * descriptor and presence of the wrapped codec, and only its type id, which
 * names the wrappers around it, is the newtype's. An error inside the wrapped
 * value, or of `wrap`, gets `.wrapped` in its path.
 */
private[protobuf] object NewtypeCodecs {

  /** The codec of the newtype `A` over `inner`, of `inner`'s family. */
  def apply[A, B](typeId: TypeId[?], inner: ProtobufCodec[B], wrap: B => A, unwrap: A => B): ProtobufCodec[A] =
    inner match {
      case message: MessageCodec[?]   => new NewtypeMessage(typeId, message.asInstanceOf[MessageCodec[B]], wrap, unwrap)
      case singular: SingularCodec[?] =>
        new NewtypeSingular(typeId, singular.asInstanceOf[SingularCodec[B]], wrap, unwrap)
      case _ => new NewtypeField(typeId, inner.asInstanceOf[FieldCodec[B]], wrap, unwrap)
    }

  /** Rethrows `error` with `.wrapped` in front of its path. */
  def fail(error: Throwable): Nothing = ProtobufCodec.rethrow(DynamicOptic.Node.Wrapped, error)
}

/**
 * A newtype over a scalar or an enum: `wrap` and `unwrap` convert each value.
 */
private[protobuf] final class NewtypeSingular[A, B](
  private[protobuf] val typeId: TypeId[?],
  inner: SingularCodec[B],
  wrap: B => A,
  unwrap: A => B
) extends SingularCodec[A] {
  def wireType: Int = inner.wireType

  def packable: Boolean = inner.packable

  def hasZero: Boolean = inner.hasZero

  def isZero(x: A): Boolean = inner.isZero(unwrap(x))

  /**
   * `wrap` of the wrapped zero value, which an absent field decodes to; `wrap`
   * may reject it.
   */
  def zeroValue: A =
    try wrap(inner.zeroValue)
    catch {
      case error if NonFatal(error) => NewtypeCodecs.fail(error)
    }

  def readValue(in: ProtobufReader): A =
    try wrap(inner.readValue(in))
    catch {
      case error if NonFatal(error) => NewtypeCodecs.fail(error)
    }

  def writeValue(x: A, out: ProtobufWriter): Unit = inner.writeValue(unwrap(x), out)

  private[protobuf] def kind: Int = inner.kind

  private[protobuf] def descriptor: ProtoType = inner.descriptor
}

/**
 * A newtype over a message: `wrap` converts the decoded body, so a slot of it
 * is a message slot like one of `inner`, and the newtype is a root message when
 * `inner` is one.
 */
private[protobuf] final class NewtypeMessage[A, B](
  private[protobuf] val typeId: TypeId[?],
  inner: MessageCodec[B],
  wrap: B => A,
  unwrap: A => B
) extends MessageCodec[A] {
  def messageDef: MessageDef = inner.messageDef

  private[protobuf] def descriptor: ProtoType = inner.descriptor

  private[protobuf] override def isRootMessage: Boolean = inner.isRootMessage

  override def decodesEmpty: Boolean = inner.decodesEmpty

  def writeBody(x: A, out: ProtobufWriter): Unit = inner.writeBody(unwrap(x), out)

  def readBody(in: ProtobufReader): A =
    try wrap(inner.readBody(in))
    catch {
      case error if NonFatal(error) => NewtypeCodecs.fail(error)
    }
}

/**
 * A newtype over an optional, repeated or map codec: `unwrap` converts the
 * value that `writeField` writes and `wrap` the one that `end` and `readMerged`
 * return, while the accumulator state is `inner`'s.
 */
private[protobuf] final class NewtypeField[A, B](
  private[protobuf] val typeId: TypeId[?],
  inner: FieldCodec[B],
  wrap: B => A,
  unwrap: A => B
) extends FieldCodec[A] {
  private[protobuf] def kind: Int = inner.kind

  private[protobuf] def descriptor: ProtoType = inner.descriptor

  private[protobuf] override def fieldLabel: FieldLabel = inner.fieldLabel

  private[protobuf] override def mergeTarget: MessageCodec[Any] = inner.mergeTarget

  def writeWireType: Int = inner.writeWireType

  def accepts(wireType: Int): Boolean = inner.accepts(wireType)

  def writeField(x: A, tagBytes: Array[Byte], out: ProtobufWriter): Unit = inner.writeField(unwrap(x), tagBytes, out)

  def begin(): AnyRef = inner.begin()

  def accept(state: AnyRef, wireType: Int, in: ProtobufReader): AnyRef =
    try inner.accept(state, wireType, in)
    catch {
      case error if NonFatal(error) => NewtypeCodecs.fail(error)
    }

  def end(state: AnyRef): A =
    try wrap(inner.end(state))
    catch {
      case error if NonFatal(error) => NewtypeCodecs.fail(error)
    }

  private[protobuf] override def readMerged(in: ProtobufReader): Any =
    try wrap(inner.readMerged(in).asInstanceOf[B])
    catch {
      case error if NonFatal(error) => NewtypeCodecs.fail(error)
    }
}
