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
import zio.blocks.maybe.Maybe
import zio.blocks.schema._
import zio.blocks.schema.binding.{Binding, Discriminator, HasBinding, RegisterOffset, Registers}
import zio.blocks.schema.derive.{BindingInstance, Deriver, InstanceOverride}
import zio.blocks.schema.protobuf.internal._
import zio.blocks.typeid.TypeId
import scala.collection.mutable.ArrayBuffer

/**
 * Derives a [[ProtobufCodec]] from a schema. [[ProtobufFormat]] uses it, so
 * `Schema#derive(ProtobufFormat)` and `Schema#derive(ProtobufCodecDeriver)`
 * derive codecs the same way. A derived codec lays values out as follows:
 *
 *   - A primitive value: a scalar such as `int32`, `int64`, `double`, `bool` or
 *     `string`, which `BigInt`, `BigDecimal`, `UUID` and the `java.time` types
 *     other than `Instant` and `Duration` use. `Instant`, `Duration` and `Unit`
 *     are the well-known messages `google.protobuf.Timestamp`,
 *     `google.protobuf.Duration` and `google.protobuf.Empty`.
 *   - A record: a message whose fields are numbered from 1 in declaration
 *     order. `@Modifier.config("protobuf.field-id", "5")` on a field gives it
 *     the number 5; a number that is not an integer, outside 1 to 536870911, in
 *     the reserved range 19000 to 19999 or used twice fails derivation with an
 *     `IllegalArgumentException`.
 *   - An `Option` or a `Maybe`: an `optional` field, left out for `None` and
 *     written for `Some`, also `Some(0)`.
 *   - An `Either`: a message with `oneof value { A left = 1; B right = 2; }`.
 *   - A variant whose cases are all objects, such as a Scala 3 enum without
 *     parameters: a proto3 `enum`, with nested enumerations flattened and
 *     values numbered from 0 in that order. `protobuf.field-id` on a case gives
 *     it any `Int`, and one case needs the number 0.
 *   - Any other variant, such as a sealed trait: a message with one
 *     `oneof value` and one member per case, numbered from 1 like fields and by
 *     `protobuf.field-id` on a case. A member is written whenever it is the
 *     value's case, zero or not, and a case object is an empty message.
 *   - A sequence: a `repeated` field, packed when its elements are written as
 *     numbers, such as `Int`, `Double`, `Boolean`, `Char`, `DayOfWeek` and enum
 *     values. A sequence of `Byte`, such as `Array[Byte]` or `Chunk[Byte]`, is
 *     `bytes`.
 *   - A map: `map<K, V>` when the key is written as an integer, a `bool` or a
 *     `string`, such as an `Int`, a `Char`, a `DayOfWeek`, a `String` or a
 *     `UUID`; otherwise, such as for a `Double` or a record key, a `repeated`
 *     field of entry messages `{ K key = 1; V value = 2; }`.
 *   - A wrapper, such as a schema made with `transform`: the wrapped value.
 *   - A value that proto3 cannot hold where it is, such as an `Option` in a
 *     `List`, a `List` in an `Option` or a `List` as a map value: a message
 *     with one field, `value = 1`, that holds it.
 *   - A `DynamicValue`: the message `DynamicValue`, whose `oneof value` has a
 *     member for each primitive type, numbered 1 to 30 in the order of
 *     `PrimitiveValue#typeIndex`, then `record_value = 31`,
 *     `variant_value = 32`, `sequence_value = 33`, `map_value = 34` and
 *     `null_value = 35`. Records, variants, sequences and maps are the messages
 *     `DynamicRecord`, `DynamicVariant`, `DynamicSequence` and `DynamicMap`,
 *     which keep the order and the duplicates of record fields, sequence
 *     elements and map entries. Decoding allows 100 levels of nested messages,
 *     and each record field or map entry takes three of them and each sequence
 *     element or variant value two, so a decoded `DynamicValue` holds at most
 *     33 nested records or maps, or 50 nested sequences or variants. `encode`
 *     writes deeper values too, and decoding them fails with
 *     `Message nesting exceeds 100 levels`.
 *
 * Fields are written in field-number order. A field whose value is the proto3
 * default, such as `0`, `false`, `""`, an empty sequence or the enum value 0,
 * is left out, and decodes to that default when it is absent. An absent message
 * field decodes to the field's Scala default value, or else to the message
 * decoded from no bytes, such as a record of absent fields or `Instant.EPOCH`.
 * An absent field of a type with no proto3 default, such as `UUID` or a
 * variant, decodes to its Scala default or fails with `Missing field number N`.
 *
 * At the top level, a value that is not a record, a `oneof` variant, an
 * `Either` or a `DynamicValue`, such as an `Int`, an enum value or a `List`, is
 * written as a message with one field, `value = 1`. Decoding errors carry the
 * path to the failing value: `.sensor` for a field, `.when[Card]` for a case
 * (`.when[Some]`, `.when[Left]` and `.when[Right]` for `Option` and `Either`),
 * `.at(1)` for an element of a sequence or for a map entry by its index,
 * `.atKey(1)` for the value of a map entry whose key came first, and `.wrapped`
 * for the inside of a wrapper. An error inside a `DynamicValue` has the path of
 * the `DynamicValue`, with no segments below it.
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
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[A]] =
    if (binding.isInstanceOf[Binding[?, ?]]) Lazy {
      val variantBinding = binding.asInstanceOf[Binding.Variant[A]]
      val isPair         = cases.length == 2
      val isMaybe        = isPair && typeId.isMaybe && cases(1).name == "Present"
      if (isMaybe || (isPair && typeId.isOption && cases(1).name == "Some")) {
        optionalCodec(cases, typeId, variantBinding, isMaybe)
      } else if (isPair && typeId.isEither) eitherCodec(cases, typeId)
      else if (cases.forall(isEnumerationCase(_))) enumCodec(cases, typeId, variantBinding)
      else oneofCodec(cases, typeId, variantBinding)
    }
    else binding.asInstanceOf[BindingInstance[ProtobufCodec, ?, A]].instance

  override def deriveSequence[F[_, _], C[_], A](
    element: Reflect[F, A],
    typeId: TypeId[C[A]],
    binding: Binding.Seq[C, A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[C[A]],
    examples: Seq[C[A]]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[C[A]]] =
    if (binding.isInstanceOf[Binding[?, ?]]) Lazy {
      val seqBinding = binding.asInstanceOf[Binding.Seq[C, A]]
      val codec      = D.instance(element.metadata).force
      (if (codec eq ScalarCodecs.byte) {
         new BytesCodec[C](typeId, seqBinding.constructor, seqBinding.deconstructor)
       } else {
         RepeatedCodec[C](
           typeId,
           ValueWrapperCodec.singular(codec),
           Reflect.typeTag(element),
           element.typeId.classTag,
           seqBinding.constructor,
           seqBinding.deconstructor
         )
       }).asInstanceOf[ProtobufCodec[C[A]]]
    }
    else binding.asInstanceOf[BindingInstance[ProtobufCodec, ?, C[A]]].instance

  override def deriveMap[F[_, _], M[_, _], K, V](
    key: Reflect[F, K],
    value: Reflect[F, V],
    typeId: TypeId[M[K, V]],
    binding: Binding.Map[M, K, V],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[M[K, V]],
    examples: Seq[M[K, V]]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[M[K, V]]] =
    if (binding.isInstanceOf[Binding[?, ?]]) Lazy {
      val mapBinding = binding.asInstanceOf[Binding.Map[M, K, V]]
      val keyCodec   = ValueWrapperCodec.singular(D.instance(key.metadata).force)
      val valueCodec = ValueWrapperCodec.singular(D.instance(value.metadata).force)
      val declared   = !ProtoModel.isMapKey(keyCodec.descriptor)
      val table      = EntryCodec.tableOf(
        keyCodec,
        Reflect.typeTag(key),
        Reflect.registerOffset(key),
        valueCodec,
        Reflect.typeTag(value),
        Reflect.registerOffset(value),
        !declared
      )
      new MapCodec[M](
        typeId,
        new EntryCodec[M](typeId, table, mapBinding.deconstructor),
        declared,
        mapBinding.constructor,
        mapBinding.deconstructor,
        k => key.toDynamicValue(k.asInstanceOf[K])
      ).asInstanceOf[ProtobufCodec[M[K, V]]]
    }
    else binding.asInstanceOf[BindingInstance[ProtobufCodec, ?, M[K, V]]].instance

  override def deriveDynamic[F[_, _]](
    binding: Binding.Dynamic,
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[DynamicValue],
    examples: Seq[DynamicValue]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[DynamicValue]] =
    if (binding.isInstanceOf[Binding[?, ?]]) Lazy(DynamicValueCodec.codec)
    else binding.asInstanceOf[BindingInstance[ProtobufCodec, ?, DynamicValue]].instance

  override def deriveWrapper[F[_, _], A, B](
    wrapped: Reflect[F, B],
    typeId: TypeId[A],
    binding: Binding.Wrapper[A, B],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect],
    defaultValue: Option[A],
    examples: Seq[A]
  )(implicit F: HasBinding[F], D: HasInstance[F]): Lazy[ProtobufCodec[A]] =
    if (binding.isInstanceOf[Binding[?, ?]]) Lazy {
      val wrapperBinding = binding.asInstanceOf[Binding.Wrapper[A, B]]
      NewtypeCodecs[A, B](typeId, D.instance(wrapped.metadata).force, wrapperBinding.wrap, wrapperBinding.unwrap)
    }
    else binding.asInstanceOf[BindingInstance[ProtobufCodec, ?, A]].instance

  override def instanceOverrides: IndexedSeq[InstanceOverride] = {
    recursiveRecordCache.remove()
    super.instanceOverrides
  }

  private[this] val recursiveRecordCache =
    new ThreadLocal[java.util.HashMap[TypeId[?], RecordShape]] {
      override def initialValue: java.util.HashMap[TypeId[?], RecordShape] = new java.util.HashMap
    }

  /**
   * Whether a case of a variant is a record without fields or an enumeration.
   */
  private[this] def isEnumerationCase[F[_, _]](term: Term[F, ?, ?]): Boolean = {
    val caseReflect = term.value
    caseReflect.asRecord.exists(_.fields.isEmpty) || caseReflect.isEnumeration
  }

  /**
   * `Option` or `Maybe` (4.4): `None`/`Absent` from the first case's record
   * constructor (the `Absent` record constructs `null`, which stands for
   * `Maybe.absent`), and `Some`/`Present` through the second case's record
   * binding.
   */
  private[this] def optionalCodec[F[_, _], A](
    cases: IndexedSeq[Term[F, A, ?]],
    typeId: TypeId[A],
    binding: Binding.Variant[A],
    isMaybe: Boolean
  )(implicit F: HasBinding[F], D: HasInstance[F]): ProtobufCodec[A] = {
    val noneConstructor = F.constructor(cases(0).value.asRecord.get.recordBinding)
    val someRecord      = cases(1).value.asRecord.get
    val someBinding     = F.record(someRecord.recordBinding)
    val elementReflect  = someRecord.fields(0).value
    val constructed     = noneConstructor.construct(Registers(noneConstructor.usedRegisters), 0L)
    val none            = if (isMaybe && (constructed == null)) Maybe.absent[Any] else constructed
    new OptionalCodec[A](
      typeId,
      ValueWrapperCodec.singular(D.instance(elementReflect.metadata).force),
      Reflect.typeTag(elementReflect),
      none.asInstanceOf[A],
      binding.discriminator,
      binding.matchers(1),
      someBinding.constructor,
      someBinding.deconstructor,
      new DynamicOptic.Node.Case(cases(1).name)
    )
  }

  /** `Either` (4.7): `oneof value { A' left = 1; B' right = 2; }`. */
  private[this] def eitherCodec[F[_, _], A](cases: IndexedSeq[Term[F, A, ?]], typeId: TypeId[A])(implicit
    D: HasInstance[F]
  ): ProtobufCodec[A] = {
    val leftReflect  = cases(0).value.asRecord.get.fields(0).value
    val rightReflect = cases(1).value.asRecord.get.fields(0).value
    val rightOffset  = Reflect.registerOffset(leftReflect)
    val left         = new FieldSlot(
      1,
      "left",
      new DynamicOptic.Node.Case(cases(0).name),
      0,
      RegisterOffset.Zero,
      Reflect.typeTag(leftReflect),
      true,
      FieldSlot.NoDefault
    )
    val right = new FieldSlot(
      2,
      "right",
      new DynamicOptic.Node.Case(cases(1).name),
      1,
      rightOffset,
      Reflect.typeTag(rightReflect),
      true,
      FieldSlot.NoDefault
    )
    left.setCodec(ValueWrapperCodec.singular(D.instance(leftReflect.metadata).force))
    right.setCodec(ValueWrapperCodec.singular(D.instance(rightReflect.metadata).force))
    val messageDef =
      new MessageDef(DefKey(typeId, DefRole.Type), MessageKind.Oneof, ProtoModel.typeBaseName(typeId))
    messageDef.oneofMembers = IndexedSeq(memberDef(left), memberDef(right))
    val table = new SlotTable(Array(left, right))
    table.init(RegisterOffset.add(rightOffset, Reflect.registerOffset(rightReflect)))
    new EitherCodec[A](typeId, table, messageDef)
  }

  /**
   * Any other variant (4.7): a message with one `oneof value`, a member per
   * case, each with a register of its own by its type tag.
   */
  private[this] def oneofCodec[F[_, _], A](
    cases: IndexedSeq[Term[F, A, ?]],
    typeId: TypeId[A],
    binding: Binding.Variant[A]
  )(implicit D: HasInstance[F]): ProtobufCodec[A] = {
    val numbers = FieldNumbers.oneofCaseNumbers(typeId, cases)
    val len     = cases.length
    val slots   = new Array[FieldSlot](len)
    var offset  = RegisterOffset.Zero
    var idx     = 0
    while (idx < len) {
      val term        = cases(idx)
      val caseReflect = term.value
      slots(idx) = new FieldSlot(
        numbers(idx),
        term.name,
        new DynamicOptic.Node.Case(term.name),
        idx,
        offset,
        Reflect.typeTag(caseReflect),
        true,
        FieldSlot.NoDefault
      )
      offset = RegisterOffset.add(Reflect.registerOffset(caseReflect), offset)
      idx += 1
    }
    idx = 0
    while (idx < len) {
      slots(idx).setCodec(ValueWrapperCodec.singular(D.instance(cases(idx).value.metadata).force))
      idx += 1
    }
    val messageDef =
      new MessageDef(DefKey(typeId, DefRole.Type), MessageKind.Oneof, ProtoModel.typeBaseName(typeId))
    messageDef.oneofMembers = slots.toIndexedSeq.map(memberDef)
    val table = new SlotTable(slots)
    table.init(offset)
    new OneofCodec[A](typeId, table, messageDef, binding.discriminator)
  }

  /**
   * An enumeration (4.7): its cases flattened depth-first into leaves, whose
   * values are built once, here, from their record constructors.
   */
  private[this] def enumCodec[F[_, _], A](
    cases: IndexedSeq[Term[F, A, ?]],
    typeId: TypeId[A],
    binding: Binding.Variant[A]
  )(implicit F: HasBinding[F]): ProtobufCodec[A] = {
    val leaves = new ArrayBuffer[Term[F, ?, ?]]
    val values = new ArrayBuffer[AnyRef]

    def flatten(terms: IndexedSeq[Term[F, ?, ?]], discriminator: Discriminator[?]): EnumTree = {
      val len    = terms.length
      val leaf   = new Array[Int](len)
      val nested = new Array[EnumTree](len)
      var idx    = 0
      while (idx < len) {
        val term = terms(idx)
        term.value.asVariant match {
          case Some(variant) => nested(idx) = flatten(variant.cases, F.discriminator(variant.variantBinding))
          case _             =>
            val constructor = F.constructor(term.value.asRecord.get.recordBinding)
            leaf(idx) = leaves.length
            leaves += term
            values += constructor.construct(Registers(constructor.usedRegisters), 0L).asInstanceOf[AnyRef]
        }
        idx += 1
      }
      new EnumTree(discriminator.asInstanceOf[Discriminator[Any]], leaf, nested)
    }

    val tree       = flatten(cases, binding.discriminator)
    val leafTerms  = leaves.toIndexedSeq
    val numbers    = FieldNumbers.enumLeafNumbers(typeId, cases, leafTerms)
    val definition = new EnumDef(DefKey(typeId, DefRole.Type), ProtoModel.typeBaseName(typeId))
    definition.values = leafTerms.indices.map(idx => EnumValueDef(leafTerms(idx).name, numbers(idx)))
    new EnumCodec[A](typeId, tree, values.toArray, numbers, definition)
  }

  /** The descriptor of the `oneof` member of `slot`. */
  private[this] def memberDef(slot: FieldSlot): FieldDef =
    FieldDef(ProtoModel.memberName(slot.name, slot.number), slot.number, slot.codec.fieldLabel, slot.codec.descriptor)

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
