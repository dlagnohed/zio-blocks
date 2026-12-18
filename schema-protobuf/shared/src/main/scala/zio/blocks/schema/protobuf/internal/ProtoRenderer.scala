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

import scala.collection.mutable

/**
 * Renders the `.proto` file of a root message from the descriptors that the
 * codecs carry (8): it collects every definition the root reaches, merges the
 * structurally equivalent ones by partition refinement (8.3), names them in the
 * two passes of 8.2 and prints them in the layout of 8.1.
 */
private[protobuf] object ProtoRenderer {

  /**
   * The file whose root message is `root`, in the package `packageName`, with
   * no `package` line for `""`. Throws `IllegalArgumentException` when
   * `packageName` breaks a package rule (`checkPackage`).
   */
  def render(root: MessageDef, packageName: String): String = {
    checkPackage(packageName)
    new Rendering(root).text(packageName)
  }

  /**
   * Throws `IllegalArgumentException` unless `packageName` is `""` or
   * identifiers `[A-Za-z_][A-Za-z0-9_]*` separated by dots (8.2), outside
   * `google.protobuf`: the file imports Google's well-known types from that
   * package, and protoc rejects a package that one of their names is a prefix
   * of (review NIT 1).
   */
  def checkPackage(packageName: String): Unit =
    if (packageName.nonEmpty) {
      if (!isPackageName(packageName)) {
        throw new IllegalArgumentException(
          "Invalid proto package name \"" + packageName + "\": expected identifiers separated by dots"
        )
      }
      if (packageName == "google.protobuf") {
        throw new IllegalArgumentException("The proto package google.protobuf belongs to Google's well-known types")
      }
      if (packageName.startsWith("google.protobuf.")) {
        throw new IllegalArgumentException(
          s"The proto package $packageName is inside google.protobuf, which belongs to Google's well-known types"
        )
      }
    }

  /**
   * Whether `name` is identifiers `[A-Za-z_][A-Za-z0-9_]*` separated by dots.
   */
  private[this] def isPackageName(name: String): Boolean = {
    var valid   = true
    var atStart = true
    var idx     = 0
    while (valid && idx < name.length) {
      val c = name.charAt(idx)
      if (c == '.') valid = !atStart
      else valid = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_' || (!atStart && c >= '0' && c <= '9')
      atStart = c == '.'
      idx += 1
    }
    valid && !atStart
  }

  /**
   * The fields of a message, then the members of its `oneof value`: the names
   * of the message's scope.
   */
  private[this] def itemsOf(message: MessageDef): IndexedSeq[FieldDef] = message.fields ++ message.oneofMembers

  /**
   * The types a field refers to: the key type of a `map<>` field, then its
   * type.
   */
  private[this] def typesOf(field: FieldDef): List[ProtoType] = field.label match {
    case FieldLabel.Map(keyType) => keyType :: field.tpe :: Nil
    case _                       => field.tpe :: Nil
  }

  /** The definition `tpe` refers to: a message or an enum of the file. */
  private[this] def definitionOf(tpe: ProtoType): Option[AnyRef] = tpe match {
    case ProtoType.MessageRef(definition) => Some(definition)
    case ProtoType.EnumRef(definition)    => Some(definition)
    case _                                => None
  }

  /**
   * The key, kind and local signature of a definition (8.3, step 2): the base
   * name and, in order, the fields and members of a message or the values of an
   * enum, with each reference by the key of its target.
   */
  private[this] def signature(definition: AnyRef): Any = definition match {
    case message: MessageDef =>
      (
        message.key,
        message.kind,
        message.baseName,
        message.fields.map(fieldSignature),
        message.oneofMembers.map(fieldSignature)
      )
    case enumDef: EnumDef => (enumDef.key, enumDef.baseName, enumDef.values)
  }

  private[this] def fieldSignature(field: FieldDef): Any = {
    val label = field.label match {
      case FieldLabel.Map(keyType) => ("map", typeSignature(keyType))
      case other                   => other
    }
    (field.name, field.number, label, typeSignature(field.tpe))
  }

  /**
   * A type as signatures compare it: a scalar or a well-known type itself, a
   * reference by its target's key.
   */
  private[this] def typeSignature(tpe: ProtoType): Any = tpe match {
    case ProtoType.MessageRef(definition) => ("message", definition.key)
    case ProtoType.EnumRef(definition)    => ("enum", definition.key)
    case other                            => other
  }

  /**
   * The id of each key by its first occurrence: equal keys get equal ids, which
   * are numbered from 0.
   */
  private[this] def denseIds(keys: collection.Seq[Any]): Array[Int] = {
    val ids = new mutable.HashMap[Any, Int]
    keys.iterator.map(key => ids.getOrElseUpdate(key, ids.size)).toArray
  }

  /**
   * The values of an enum in the order the file lists them: the value numbered
   * 0, then the others in order.
   */
  private[this] def printedValues(definition: EnumDef): IndexedSeq[EnumValueDef] = {
    val values = definition.values
    val zero   = values.indexWhere(_.number == 0)
    if (zero <= 0) values
    else values(zero) +: values.patch(zero, Nil, 1)
  }

  /**
   * The field rule of 8.2 upper-cased, as an enum value name and the prefix of
   * one take it.
   */
  private[this] def upperSnake(name: String, number: Int): String = {
    val snake = ProtoModel.fieldName(name, number)
    val sb    = new java.lang.StringBuilder(snake.length)
    var idx   = 0
    while (idx < snake.length) {
      sb.append(toUpper(snake.charAt(idx)))
      idx += 1
    }
    sb.toString
  }

  /**
   * protoc's default JSON name of a field: each `_` dropped and the character
   * after it upper-cased.
   */
  private[this] def jsonName(name: String): String = camel(name, upperFirst = false, lowerRest = false)

  /**
   * protoc's `MapEntryName`: the type it nests in the message of a `map<>`
   * field named `name`.
   */
  private[this] def mapEntryName(name: String): String = camel(name, upperFirst = true, lowerRest = false) + "Entry"

  /**
   * protoc's `EnumValueToPascalCase`: the key by which it compares the values
   * of an enum after their prefix.
   */
  private[this] def pascalKey(part: String): String = camel(part, upperFirst = true, lowerRest = true)

  /**
   * `name` with each `_` dropped and the character after it upper-cased, the
   * first one too when `upperFirst`, and every other letter lower-cased when
   * `lowerRest`. Only ASCII letters change case, as in protoc.
   */
  private[this] def camel(name: String, upperFirst: Boolean, lowerRest: Boolean): String = {
    val sb    = new java.lang.StringBuilder(name.length)
    var upper = upperFirst
    var idx   = 0
    while (idx < name.length) {
      val c = name.charAt(idx)
      if (c == '_') upper = true
      else {
        sb.append(
          if (upper) toUpper(c)
          else if (lowerRest) toLower(c)
          else c
        )
        upper = false
      }
      idx += 1
    }
    sb.toString
  }

  private[this] def toUpper(c: Char): Char = if (c >= 'a' && c <= 'z') (c - 32).toChar else c

  private[this] def toLower(c: Char): Char = if (c >= 'A' && c <= 'Z') (c + 32).toChar else c

  /**
   * One rendering of the file of `root`: the definitions it reaches, their
   * classes of structurally equivalent definitions, the order of the classes
   * and their final names. Every step is a function of the descriptors alone,
   * so the text is deterministic.
   */
  private final class Rendering(root: MessageDef) {

    /**
     * Every `MessageDef` and `EnumDef` that the root reaches, by identity, the
     * root first (8.3, step 1).
     */
    private[this] val definitions = new mutable.ArrayBuffer[AnyRef]

    private[this] val indexes = new java.util.IdentityHashMap[AnyRef, Integer]

    /** The index of `definition`, which is added when it is new. */
    private[this] def indexOf(definition: AnyRef): Int = {
      val known = indexes.get(definition)
      if (known ne null) known.intValue
      else {
        val idx = definitions.length
        definitions += definition
        indexes.put(definition, Integer.valueOf(idx))
        idx
      }
    }

    /**
     * For each definition, the definitions its fields and members refer to, by
     * index, in their order.
     */
    private[this] val references: Array[Array[Int]] = {
      val result = new mutable.ArrayBuffer[Array[Int]]
      indexOf(root)
      while (result.length < definitions.length) {
        result += (definitions(result.length) match {
          case message: MessageDef => itemsOf(message).flatMap(typesOf).flatMap(definitionOf).map(indexOf).toArray
          case _                   => Array.emptyIntArray
        })
      }
      result.toArray
    }

    /**
     * The class of each definition: the coarsest partition by key, kind and
     * local signature whose members refer, position by position, into equal
     * classes (8.3, steps 2 and 3). Each round splits classes or ends the loop.
     */
    private[this] val classes: Array[Int] = {
      var current = denseIds(definitions.map(signature))
      var stable  = false
      while (!stable) {
        val previous = current
        val next     =
          denseIds(definitions.indices.map(idx => (previous(idx), references(idx).toList.map(previous(_)))))
        stable = next.max == previous.max
        current = next
      }
      current
    }

    private[this] val classCount: Int = classes.max + 1

    /**
     * One definition per class, in the order of first reference in a
     * depth-first walk from the root over fields and members in declaration
     * order (8.1): the definition through which the walk first reaches its
     * class, which the file renders.
     */
    private[this] val order: Array[Int] = {
      val result                = new mutable.ArrayBuffer[Int]
      val visited               = new Array[Boolean](classCount)
      val stack                 = new mutable.ArrayBuffer[Int]
      val positions             = new mutable.ArrayBuffer[Int]
      def enter(idx: Int): Unit = {
        visited(classes(idx)) = true
        result += idx
        stack += idx
        positions += 0
      }
      enter(0)
      while (stack.nonEmpty) {
        val top     = stack.length - 1
        val targets = references(stack(top))
        val pos     = positions(top)
        if (pos < targets.length) {
          positions(top) = pos + 1
          val target = targets(pos)
          if (!visited(classes(target))) enter(target)
        } else {
          stack.remove(top)
          positions.remove(top)
        }
      }
      result.toArray
    }

    /** The final name of each class (8.2, pass 1). */
    private[this] val typeNames = new Array[String](classCount)

    /**
     * The final names of the values of each enum class, in the order the file
     * lists them (8.2, pass 1).
     */
    private[this] val valueNames = new Array[IndexedSeq[String]](classCount)

    // Pass 1: messages, enums and enum values share one table of file-scope names, filled in output order. A type
    // whose base name is taken gets the first free of 2, 3, ...; an enum value whose name is taken, or whose part after
    // the prefix has the PascalCase key of an earlier value of its enum, gets the first of _2, _3, ... that is neither.
    locally {
      val taken                      = new mutable.HashSet[String]
      def free(base: String): String = {
        var name   = base
        var suffix = 2
        while (taken.contains(name)) {
          name = base + suffix
          suffix += 1
        }
        taken += name
        name
      }
      order.foreach { idx =>
        val cls = classes(idx)
        definitions(idx) match {
          case message: MessageDef => typeNames(cls) = free(message.baseName)
          case enumDef: EnumDef    =>
            val name   = free(enumDef.baseName)
            val prefix = upperSnake(name, 0) + "_"
            val keys   = new mutable.HashSet[String]
            typeNames(cls) = name
            valueNames(cls) = printedValues(enumDef).map { value =>
              val part      = upperSnake(value.name, value.number)
              var candidate = part
              var suffix    = 2
              while (taken.contains(prefix + candidate) || keys.contains(pascalKey(candidate))) {
                candidate = part + "_" + suffix
                suffix += 1
              }
              taken += prefix + candidate
              keys += pascalKey(candidate)
              prefix + candidate
            }
        }
      }
    }

    /**
     * The final names of the fields and members of each message class, in
     * declaration order (8.2, pass 2).
     */
    private[this] val fieldNames = new Array[IndexedSeq[String]](classCount)

    // Pass 2, per message once every type name is final: a field takes the first of name, name_2, name_3, ... whose
    // name and default JSON name no earlier field has, that is not `value` in a message with a `oneof value`, and,
    // for a `map<>` field, whose entry type is neither an earlier `map<>` field's nor the name of a type that a field
    // of the message refers to, which the entry type would hide.
    locally {
      order.foreach { idx =>
        definitions(idx) match {
          case message: MessageDef =>
            val referenced = references(idx).iterator.map(target => typeNames(classes(target))).toSet
            val hasOneof   = message.oneofMembers.nonEmpty
            val names      = new mutable.HashSet[String]
            val jsonNames  = new mutable.HashSet[String]
            val entryNames = new mutable.HashSet[String]
            fieldNames(classes(idx)) = itemsOf(message).map { field =>
              val isMap = field.label.isInstanceOf[FieldLabel.Map]

              def collides(candidate: String): Boolean =
                names.contains(candidate) || jsonNames.contains(jsonName(candidate)) ||
                  (hasOneof && candidate == "value") ||
                  (isMap && {
                    val entry = mapEntryName(candidate)
                    entryNames.contains(entry) || referenced.contains(entry)
                  })

              var name   = field.name
              var suffix = 2
              while (collides(name)) {
                name = field.name + "_" + suffix
                suffix += 1
              }
              names += name
              jsonNames += jsonName(name)
              if (isMap) entryNames += mapEntryName(name)
              name
            }
          case _ => ()
        }
      }
    }

    /**
     * The text of the file (8.1), with the imports of the well-known types its
     * definitions use.
     */
    def text(packageName: String): String = {
      val imports = new mutable.TreeSet[String]
      val body    = new java.lang.StringBuilder
      order.foreach { idx =>
        body.append('\n')
        definitions(idx) match {
          case message: MessageDef => printMessage(body, message, classes(idx), imports)
          case enumDef: EnumDef    => printEnum(body, enumDef, classes(idx))
        }
      }
      val out = new java.lang.StringBuilder
      out.append("syntax = \"proto3\";\n")
      if (packageName.nonEmpty) out.append("\npackage ").append(packageName).append(";\n")
      if (imports.nonEmpty) {
        out.append('\n')
        imports.foreach(path => out.append("import \"").append(path).append("\";\n"))
      }
      out.append(body).toString
    }

    private[this] def printMessage(
      out: java.lang.StringBuilder,
      message: MessageDef,
      cls: Int,
      imports: mutable.Set[String]
    ): Unit = {
      val names = fieldNames(cls)
      out.append("message ").append(typeNames(cls)).append(" {")
      if (names.isEmpty) out.append("}\n")
      else {
        out.append('\n')
        val fieldCount = message.fields.length
        var idx        = 0
        while (idx < fieldCount) {
          printField(out, "  ", message.fields(idx), names(idx), imports)
          idx += 1
        }
        if (message.oneofMembers.nonEmpty) {
          out.append("  oneof value {\n")
          idx = 0
          while (idx < message.oneofMembers.length) {
            printField(out, "    ", message.oneofMembers(idx), names(fieldCount + idx), imports)
            idx += 1
          }
          out.append("  }\n")
        }
        out.append("}\n")
      }
    }

    private[this] def printField(
      out: java.lang.StringBuilder,
      indent: String,
      field: FieldDef,
      name: String,
      imports: mutable.Set[String]
    ): Unit = {
      out.append(indent)
      field.label match {
        case FieldLabel.Singular     => out.append(typeName(field.tpe, imports))
        case FieldLabel.Optional     => out.append("optional ").append(typeName(field.tpe, imports))
        case FieldLabel.Repeated     => out.append("repeated ").append(typeName(field.tpe, imports))
        case FieldLabel.Map(keyType) =>
          out.append("map<").append(typeName(keyType, imports)).append(", ").append(typeName(field.tpe, imports))
          out.append('>')
      }
      out.append(' ').append(name).append(" = ").append(field.number).append(";\n")
    }

    private[this] def printEnum(out: java.lang.StringBuilder, definition: EnumDef, cls: Int): Unit = {
      out.append("enum ").append(typeNames(cls)).append(" {\n")
      val names = valueNames(cls)
      printedValues(definition).iterator.zip(names.iterator).foreach { case (value, name) =>
        out.append("  ").append(name).append(" = ").append(value.number).append(";\n")
      }
      out.append("}\n")
    }

    /**
     * `tpe` as the file writes it: a scalar by its name, a well-known type with
     * a leading dot (and its import added), a definition of the file by the
     * final name of its class (8.2).
     */
    private[this] def typeName(tpe: ProtoType, imports: mutable.Set[String]): String = tpe match {
      case ProtoType.Scalar(name)                    => name
      case ProtoType.WellKnown(fullName, importPath) =>
        imports += importPath
        "." + fullName
      case ProtoType.MessageRef(definition) => typeNames(classes(indexes.get(definition).intValue))
      case ProtoType.EnumRef(definition)    => typeNames(classes(indexes.get(definition).intValue))
    }
  }
}
