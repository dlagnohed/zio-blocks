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

import zio.blocks.schema.NameMapper
import zio.blocks.typeid.{TypeId, TypeIdPrinter, TypeRepr}

/** The Protobuf type of a field, as a codec's descriptor gives it. */
private[protobuf] sealed trait ProtoType

private[protobuf] object ProtoType {

  /** A scalar type such as `int32` or `string`. */
  final case class Scalar(name: String) extends ProtoType

  /**
   * A well-known type, rendered as `.` + `fullName` and imported from
   * `importPath`.
   */
  final case class WellKnown(fullName: String, importPath: String) extends ProtoType

  /** A message defined in the generated file. */
  final case class MessageRef(definition: MessageDef) extends ProtoType

  /** An enum defined in the generated file. */
  final case class EnumRef(definition: EnumDef) extends ProtoType

  val Timestamp: WellKnown = WellKnown("google.protobuf.Timestamp", "google/protobuf/timestamp.proto")
  val Duration: WellKnown  = WellKnown("google.protobuf.Duration", "google/protobuf/duration.proto")
  val Empty: WellKnown     = WellKnown("google.protobuf.Empty", "google/protobuf/empty.proto")
}

/** The role of a definition in its `DefKey`. */
private[protobuf] sealed trait DefRole

private[protobuf] object DefRole {

  /**
   * Records, `oneof` variants, `Either`, enums and the `DynamicValue` family.
   */
  case object Type extends DefRole

  /** Value wrappers and root wrappers, keyed by the wrapped codec's type. */
  case object Wrapper extends DefRole

  /** Declared map entries, keyed by the map type. */
  case object Entry extends DefRole
}

/**
 * What a definition stands for, which the renderer groups definitions by (8.3).
 */
private[protobuf] final case class DefKey(typeId: TypeId[?], role: DefRole)

/** The kind of a message definition. */
private[protobuf] sealed trait MessageKind

private[protobuf] object MessageKind {
  case object Record  extends MessageKind
  case object Oneof   extends MessageKind
  case object Wrapper extends MessageKind
  case object Entry   extends MessageKind
}

/** The label of a field: how often it occurs and how it is declared. */
private[protobuf] sealed trait FieldLabel

private[protobuf] object FieldLabel {
  case object Singular extends FieldLabel
  case object Optional extends FieldLabel
  case object Repeated extends FieldLabel

  /** A `map<keyType, type>` field. */
  final case class Map(keyType: ProtoType) extends FieldLabel
}

/**
 * A field of a message definition: `name` is the field rule of 8.2 applied to
 * the Scala name, before collision suffixes.
 */
private[protobuf] final case class FieldDef(name: String, number: Int, label: FieldLabel, tpe: ProtoType)

/**
 * A message of the generated file. The fields are mutable so that a recursive
 * definition can refer to itself: the deriver creates the definition first and
 * fills its fields once the field codecs exist. Equality is identity.
 */
private[protobuf] final class MessageDef(val key: DefKey, val kind: MessageKind, val baseName: String) {
  var fields: IndexedSeq[FieldDef] = IndexedSeq.empty

  /** The members of the `oneof value` of a `oneof` message. */
  var oneofMembers: IndexedSeq[FieldDef] = IndexedSeq.empty
}

/**
 * A value of an enum definition: the Scala case name and the value's number.
 */
private[protobuf] final case class EnumValueDef(name: String, number: Int)

/** An enum of the generated file. Equality is identity. */
private[protobuf] final class EnumDef(val key: DefKey, val baseName: String) {
  var values: IndexedSeq[EnumValueDef] = IndexedSeq.empty
}

/** The naming rules of 8.2 that the descriptors carry. */
private[protobuf] object ProtoModel {

  /**
   * The base name of a message or enum: the type's simple name followed by the
   * names of its type arguments (`Box[Int]` is `BoxInt`), with characters
   * outside ASCII `[A-Za-z0-9_]` dropped, `Type` for an empty result, a `T`
   * before a leading digit and a leading letter upper-cased.
   */
  def typeBaseName(typeId: TypeId[?]): String = {
    val raw = new java.lang.StringBuilder
    appendTypeName(raw, typeId)
    val sb  = new java.lang.StringBuilder
    var idx = 0
    while (idx < raw.length) {
      val c = raw.charAt(idx)
      if (isIdentifierChar(c)) sb.append(c)
      idx += 1
    }
    if (sb.length == 0) "Type"
    else {
      val first = sb.charAt(0)
      if (first >= '0' && first <= '9') "T" + sb.toString
      else if (first >= 'a' && first <= 'z') {
        sb.setCharAt(0, (first - 32).toChar)
        sb.toString
      } else sb.toString
    }
  }

  /**
   * The base name of the value wrapper or root wrapper of a codec of `typeId`.
   */
  def wrapperBaseName(typeId: TypeId[?]): String = typeBaseName(typeId) + "Value"

  /** The base name of the declared entry message of a map of `typeId`. */
  def entryBaseName(typeId: TypeId[?]): String = typeBaseName(typeId) + "Entry"

  /**
   * Whether `tpe` is a type that proto3 allows as the key of a `map<>` field:
   * one of the ten integer types, `bool` or `string` (4.6).
   */
  def isMapKey(tpe: ProtoType): Boolean = tpe match {
    case ProtoType.Scalar(name) => mapKeyScalars.contains(name)
    case _                      => false
  }

  private[this] val mapKeyScalars: Set[String] = Set(
    "int32",
    "int64",
    "uint32",
    "uint64",
    "sint32",
    "sint64",
    "fixed32",
    "fixed64",
    "sfixed32",
    "sfixed64",
    "bool",
    "string"
  )

  /**
   * The field rule of 8.2: `NameMapper.SnakeCase` of `scalaName` with every
   * character outside ASCII `[A-Za-z0-9_]` replaced by `_`, `field_<number>`
   * (`field_neg_<digits>` for a negative number) when no ASCII letter or digit
   * is left, and a `_` before a leading digit.
   */
  def fieldName(scalaName: String, number: Int): String = {
    val snake    = NameMapper.SnakeCase(scalaName)
    val sb       = new java.lang.StringBuilder(snake.length)
    var hasAlnum = false
    var idx      = 0
    while (idx < snake.length) {
      val c = snake.charAt(idx)
      if (isIdentifierChar(c)) {
        sb.append(c)
        if (c != '_') hasAlnum = true
      } else sb.append('_')
      idx += 1
    }
    if (!hasAlnum) "field_" + numberName(number)
    else {
      val first = sb.charAt(0)
      if (first >= '0' && first <= '9') "_" + sb.toString
      else sb.toString
    }
  }

  /**
   * The name of a `oneof` member: the field rule applied to the case name after
   * its last `.`, so the union case `java.lang.String` gives `string`.
   */
  def memberName(caseName: String, number: Int): String =
    fieldName(caseName.substring(caseName.lastIndexOf('.') + 1), number)

  /** `number` as a name part: its digits, after `neg_` when it is negative. */
  def numberName(number: Int): String =
    if (number < 0) "neg_" + number.toString.stripPrefix("-")
    else number.toString

  private[this] def appendTypeName(sb: java.lang.StringBuilder, typeId: TypeId[?]): Unit = {
    sb.append(typeId.name)
    typeId.typeArgs.foreach(arg => appendReprName(sb, arg))
  }

  private[this] def appendReprName(sb: java.lang.StringBuilder, repr: TypeRepr): Unit = repr match {
    case TypeRepr.Ref(id)              => appendTypeName(sb, id)
    case TypeRepr.Applied(tycon, args) =>
      appendReprName(sb, tycon)
      args.foreach(arg => appendReprName(sb, arg))
    case other =>
      val printed = TypeIdPrinter.render(other)
      var idx     = 0
      while (idx < printed.length) {
        val c = printed.charAt(idx)
        if (Character.isLetterOrDigit(c)) sb.append(c)
        idx += 1
      }
  }

  private[this] def isIdentifierChar(c: Char): Boolean =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
}
