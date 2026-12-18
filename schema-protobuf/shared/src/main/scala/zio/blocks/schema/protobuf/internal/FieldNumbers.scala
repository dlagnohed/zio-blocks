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

import zio.blocks.schema.{Modifier, Term}
import zio.blocks.typeid.TypeId

/**
 * Reads and validates the `protobuf.field-id` numbers of section 5. Every check
 * throws an `IllegalArgumentException` with the message of 5.3, from inside the
 * `Lazy` of the record or variant codec being derived: `recordFieldNumbers` for
 * record fields, `oneofCaseNumbers` for the members of a `oneof` variant and
 * `enumLeafNumbers` for the values of an enum. `Option`, `Maybe` and `Either`
 * have fixed numbers and never read the key.
 */
private[protobuf] object FieldNumbers {
  final val Key = "protobuf.field-id"

  /** The value of the first `protobuf.field-id` config among `modifiers`. */
  def configValue(modifiers: Seq[Modifier]): Option[String] =
    modifiers.collectFirst { case config: Modifier.config if config.key == Key => config.value }

  /**
   * Parses `value` with `String#toIntOption`. `subject` names what carries the
   * key, such as `field id of example.Order`.
   */
  def parse(value: String, subject: String): Int =
    value.toIntOption match {
      case Some(number) => number
      case _            => throw new IllegalArgumentException(s"Invalid $Key \"$value\" on $subject: expected an integer")
    }

  /** Checks a message field number or `oneof` member number against 5.2. */
  def checkMessageNumber(number: Int, subject: String): Unit = {
    if (number < 1 || number > WireType.MaxFieldNumber) {
      throw new IllegalArgumentException(
        s"$Key $number on $subject is out of range: message field numbers go from 1 to ${WireType.MaxFieldNumber}"
      )
    }
    if (number >= WireType.FirstReservedNumber && number <= WireType.LastReservedNumber) {
      throw new IllegalArgumentException(
        s"$Key $number on $subject is in the range ${WireType.FirstReservedNumber} to ${WireType.LastReservedNumber}, which Protobuf reserves"
      )
    }
  }

  /**
   * Fails on the first of `names` whose number an earlier one already has,
   * naming the earlier one first: `<kinds> a and b of <owner> both have the
   * number 1`, where `kinds` is `Fields` or `Cases` and `owner` the type's full
   * name (after `enum ` for an enum).
   */
  def checkDuplicates(kinds: String, names: IndexedSeq[String], numbers: Array[Int], owner: String): Unit = {
    val first = new java.util.HashMap[Int, String]
    var idx   = 0
    while (idx < numbers.length) {
      val number  = numbers(idx)
      val earlier = first.get(number)
      if (earlier ne null) {
        throw new IllegalArgumentException(s"$kinds $earlier and ${names(idx)} of $owner both have the number $number")
      }
      first.put(number, names(idx))
      idx += 1
    }
  }

  /**
   * The value of the key on a variant case (5.1): the first one in the case
   * term's modifiers, which have the derivation overrides in front, else the
   * first one in the case value's own modifiers, which is where a Scala 3 enum
   * singleton case carries it.
   */
  def caseConfigValue(term: Term[?, ?, ?]): Option[String] =
    configValue(term.modifiers) match {
      case None => configValue(term.value.modifiers)
      case some => some
    }

  /**
   * The numbers of the members of a `oneof` variant (5.1): each case's key
   * (`caseConfigValue`), else its position + 1. Each key is parsed and
   * range-checked as a message field number in declaration order, then
   * duplicates are checked (5.2).
   */
  def oneofCaseNumbers[F[_, _], S](typeId: TypeId[?], cases: IndexedSeq[Term[F, S, ?]]): Array[Int] = {
    val owner   = typeId.fullName
    val len     = cases.length
    val numbers = new Array[Int](len)
    var idx     = 0
    while (idx < len) {
      val term = cases(idx)
      numbers(idx) = caseConfigValue(term) match {
        case Some(value) =>
          val subject = s"case ${term.name} of $owner"
          val number  = parse(value, subject)
          checkMessageNumber(number, subject)
          number
        case _ => idx + 1
      }
      idx += 1
    }
    checkDuplicates("Cases", cases.map(_.name), numbers, owner)
    numbers
  }

  /**
   * The numbers of the `leaves` of an enumeration whose cases are `cases`,
   * flattened depth-first (5.1, 5.2). First every intermediate case, a nested
   * enumeration, is checked to carry no key. Then each leaf's key is parsed in
   * order, any `Int`, defaulting to the leaf's position; then duplicates are
   * checked, and the enum needs a leaf numbered 0, as proto3 does. Messages
   * name the cases with the outer enum, `typeId`.
   */
  def enumLeafNumbers[F[_, _]](
    typeId: TypeId[?],
    cases: IndexedSeq[Term[F, ?, ?]],
    leaves: IndexedSeq[Term[F, ?, ?]]
  ): Array[Int] = {
    val owner = typeId.fullName
    checkIntermediates(cases, owner)
    val len     = leaves.length
    val numbers = new Array[Int](len)
    var idx     = 0
    while (idx < len) {
      val leaf = leaves(idx)
      numbers(idx) = caseConfigValue(leaf) match {
        case Some(value) => parse(value, s"case ${leaf.name} of enum $owner")
        case _           => idx
      }
      idx += 1
    }
    checkDuplicates("Cases", leaves.map(_.name), numbers, s"enum $owner")
    if (!numbers.contains(0)) {
      throw new IllegalArgumentException(s"Enum $owner has no case numbered 0, which proto3 requires")
    }
    numbers
  }

  private[this] def checkIntermediates[F[_, _]](cases: IndexedSeq[Term[F, ?, ?]], owner: String): Unit =
    cases.foreach { term =>
      term.value.asVariant match {
        case Some(variant) =>
          if (caseConfigValue(term).isDefined) {
            throw new IllegalArgumentException(
              s"$Key on case ${term.name} of enum $owner is not allowed: ${term.name} is a nested enumeration, so number its cases instead"
            )
          }
          checkIntermediates(variant.cases, owner)
        case _ => ()
      }
    }

  /**
   * The numbers of a record's fields (5.1): the first `protobuf.field-id` in
   * the field term's modifiers, else the position + 1. Each key is parsed and
   * range-checked in declaration order, then duplicates are checked (5.2).
   */
  def recordFieldNumbers[F[_, _], S](typeId: TypeId[?], fields: IndexedSeq[Term[F, S, ?]]): Array[Int] = {
    val owner   = typeId.fullName
    val len     = fields.length
    val numbers = new Array[Int](len)
    var idx     = 0
    while (idx < len) {
      val field = fields(idx)
      numbers(idx) = configValue(field.modifiers) match {
        case Some(value) =>
          val subject = s"field ${field.name} of $owner"
          val number  = parse(value, subject)
          checkMessageNumber(number, subject)
          number
        case _ => idx + 1
      }
      idx += 1
    }
    checkDuplicates("Fields", fields.map(_.name), numbers, owner)
    numbers
  }
}
