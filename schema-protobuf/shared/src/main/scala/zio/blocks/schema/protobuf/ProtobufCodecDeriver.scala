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

import zio.blocks.docs.Doc
import zio.blocks.schema._
import zio.blocks.schema.binding.{Binding, HasBinding, RegisterOffset}
import zio.blocks.schema.derive.{BindingInstance, Deriver, InstanceOverride}
import zio.blocks.schema.protobuf.internal._
import zio.blocks.typeid.TypeId

/**
 * Derives a [[ProtobufCodec]] from a schema. [[ProtobufFormat]] uses it, so
 * `Schema#derive(ProtobufFormat)` and `Schema#derive(ProtobufCodecDeriver)`
 * derive codecs the same way. A derived codec lays values out as follows:
 *
 *   - A primitive value: a scalar such as `int32`, `int64`, `double`, `bool`
 *     or `string`, which `BigInt`, `BigDecimal`, `UUID` and the `java.time`
 *     types other than `Instant` and `Duration` use. `Instant`, `Duration` and
 *     `Unit` are the well-known messages `google.protobuf.Timestamp`,
 *     `google.protobuf.Duration` and `google.protobuf.Empty`.
 *   - A record: a message whose fields are numbered from 1 in declaration
 *     order. `@Modifier.config("protobuf.field-id", "5")` on a field gives it
 *     the number 5; a number that is not an integer, outside 1 to 536870911,
 *     in the reserved range 19000 to 19999 or used twice fails derivation with
 *     an `IllegalArgumentException`.
 *   - Variants, sequences, maps, wrappers and `DynamicValue` are not
 *     implemented yet: deriving a codec that contains one fails with an
 *     `UnsupportedOperationException`.
 *
 * Fields are written in field-number order. A field whose value is the proto3
 * default, such as `0`, `false` or `""`, is left out, and decodes to that
 * default when it is absent. An absent message field decodes to the field's
 * Scala default value, or else to the message decoded from no bytes, such as
 * a record of absent fields or `Instant.EPOCH`. An absent field of a type with
 * no proto3 default, such as `UUID`, decodes to its Scala default or fails with
 * `Missing field number N`.
 *
 * A value that is not a record is written as a message with one field,
 * `value = 1`. Decoding errors carry the path to the failing value, such as
 * `.sensor` for a field.
 *
 * {{{
 * import zio.blocks.schema._
 *
 * case class Delta(change: Long)
 * object Delta {
 *   implicit val schema: Schema[Delta] = Schema.derived
 * }
 *
 * val zigZag = Schema[Delta].derive(ProtobufCodecDeriver.withInstance[Long](ProtobufCodec.sint64Codec))
 * val plain  = Schema[Delta].derive(ProtobufFormat)
 *
 * zigZag.encode(Delta(-2)).length // 2
 * plain.encode(Delta(-2)).length  // 11
 * }}}
 */
object ProtobufCodecDeriver extends Deriver[ProtobufCodec] {

  override def derivePrimitive[A](
    primitiveType: PrimitiveType[A],
    typeId: TypeId[A],
    binding: Binding.Primitive[A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  ): Lazy[ProtobufCodec[A]] = {
    if (binding.isInstanceOf[Binding[?, ?]]) Lazy(primitiveCodec(primitiveType))
    else binding.asInstanceOf[BindingInstance[ProtobufCodec, ?, A]].instance
  }.asInstanceOf[Lazy[ProtobufCodec[A]]]

  override def deriveRecord[F[_, _], A](
    fields: IndexedSeq[Term[F, A, ?]],
    typeId: TypeId[A],
    binding: Binding.Record[A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[A]] =
    if (binding.isInstanceOf[Binding[?, ?]]) Lazy {
      val recordBinding = binding.asInstanceOf[Binding.Record[A]]
      val isRecursive   = fields.exists(_.value.isInstanceOf[Reflect.Deferred[F, ?]])
      var shape         =
        if (isRecursive) recursiveRecordCache.get.get(typeId)
        else null
      if (shape eq null) {
        val numbers = FieldNumbers.recordFieldNumbers(typeId, fields)
        val len     = fields.length
        val slots   = new Array[FieldSlot](len)
        var offset  = RegisterOffset.Zero
        var idx     = 0
        while (idx < len) {
          val field        = fields(idx)
          val fieldReflect = field.value
          slots(idx) = new FieldSlot(
            numbers(idx),
            field.name,
            new DynamicOptic.Node.Field(field.name),
            -1,
            offset,
            Reflect.typeTag(fieldReflect),
            false,
            fieldReflect.getDefaultValue match {
              case Some(value) => value
              case _           => FieldSlot.NoDefault
            }
          )
          offset = RegisterOffset.add(Reflect.registerOffset(fieldReflect), offset)
          idx += 1
        }
        val messageDef =
          new MessageDef(DefKey(typeId, DefRole.Type), MessageKind.Record, ProtoModel.typeBaseName(typeId))
        shape = new RecordShape(new SlotTable(slots), messageDef)
        if (isRecursive) recursiveRecordCache.get.put(typeId, shape)
        idx = 0
        while (idx < len) {
          slots(idx).setCodec(D.instance(fields(idx).value.metadata).force)
          idx += 1
        }
        messageDef.fields = slots.toIndexedSeq.map { slot =>
          FieldDef(
            ProtoModel.fieldName(slot.name, slot.number),
            slot.number,
            slot.codec.fieldLabel,
            slot.codec.descriptor
          )
        }
        shape.table.init(recordBinding.constructor.usedRegisters)
      }
      new RecordCodec[A](typeId, shape.table, shape.messageDef, recordBinding)
    }
    else binding.asInstanceOf[BindingInstance[ProtobufCodec, ?, A]].instance

  override def deriveVariant[F[_, _], A](
    cases: IndexedSeq[Term[F, A, ?]],
    typeId: TypeId[A],
    binding: Binding.Variant[A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[A]] = notImplemented("variant")

  override def deriveSequence[F[_, _], C[_], A](
    element: Reflect[F, A],
    typeId: TypeId[C[A]],
    binding: Binding.Seq[C, A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[C[A]],
    examples: Seq[C[A]]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[C[A]]] = notImplemented("sequence")

  override def deriveMap[F[_, _], M[_, _], K, V](
    key: Reflect[F, K],
    value: Reflect[F, V],
    typeId: TypeId[M[K, V]],
    binding: Binding.Map[M, K, V],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[M[K, V]],
    examples: Seq[M[K, V]]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[M[K, V]]] = notImplemented("map")

  override def deriveDynamic[F[_, _]](
    binding: Binding.Dynamic,
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[DynamicValue],
    examples: Seq[DynamicValue]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[DynamicValue]] = notImplemented("dynamic value")

  override def deriveWrapper[F[_, _], A, B](
    wrapped: Reflect[F, B],
    typeId: TypeId[A],
    binding: Binding.Wrapper[A, B],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[A]] = notImplemented("wrapper")

  override def instanceOverrides: IndexedSeq[InstanceOverride] = {
    recursiveRecordCache.remove()
    super.instanceOverrides
  }

  private[this] val recursiveRecordCache =
    new ThreadLocal[java.util.HashMap[TypeId[?], RecordShape]] {
      override def initialValue: java.util.HashMap[TypeId[?], RecordShape] = new java.util.HashMap
    }

  private[this] def notImplemented[A](kind: String): Lazy[ProtobufCodec[A]] =
    Lazy(throw new UnsupportedOperationException(s"schema-protobuf: $kind codecs are not implemented yet"))

  private[this] def primitiveCodec(primitiveType: PrimitiveType[?]): ProtobufCodec[?] = primitiveType match {
    case _: PrimitiveType.Unit.type      => WellKnownCodecs.empty
    case _: PrimitiveType.Boolean        => ScalarCodecs.boolean
    case _: PrimitiveType.Byte           => ScalarCodecs.byte
    case _: PrimitiveType.Short          => ScalarCodecs.short
    case _: PrimitiveType.Int            => ScalarCodecs.int32
    case _: PrimitiveType.Long           => ScalarCodecs.int64
    case _: PrimitiveType.Float          => ScalarCodecs.float
    case _: PrimitiveType.Double         => ScalarCodecs.double
    case _: PrimitiveType.Char           => ScalarCodecs.char
    case _: PrimitiveType.String         => ScalarCodecs.string
    case _: PrimitiveType.BigInt         => ScalarCodecs.bigInt
    case _: PrimitiveType.BigDecimal     => ScalarCodecs.bigDecimal
    case _: PrimitiveType.DayOfWeek      => ScalarCodecs.dayOfWeek
    case _: PrimitiveType.Duration       => WellKnownCodecs.duration
    case _: PrimitiveType.Instant        => WellKnownCodecs.timestamp
    case _: PrimitiveType.LocalDate      => ScalarCodecs.localDate
    case _: PrimitiveType.LocalDateTime  => ScalarCodecs.localDateTime
    case _: PrimitiveType.LocalTime      => ScalarCodecs.localTime
    case _: PrimitiveType.Month          => ScalarCodecs.month
    case _: PrimitiveType.MonthDay       => ScalarCodecs.monthDay
    case _: PrimitiveType.OffsetDateTime => ScalarCodecs.offsetDateTime
    case _: PrimitiveType.OffsetTime     => ScalarCodecs.offsetTime
    case _: PrimitiveType.Period         => ScalarCodecs.period
    case _: PrimitiveType.Year           => ScalarCodecs.year
    case _: PrimitiveType.YearMonth      => ScalarCodecs.yearMonth
    case _: PrimitiveType.ZoneId         => ScalarCodecs.zoneId
    case _: PrimitiveType.ZoneOffset     => ScalarCodecs.zoneOffset
    case _: PrimitiveType.ZonedDateTime  => ScalarCodecs.zonedDateTime
    case _: PrimitiveType.Currency       => ScalarCodecs.currency
    case _: PrimitiveType.UUID           => ScalarCodecs.uuid
  }
}
