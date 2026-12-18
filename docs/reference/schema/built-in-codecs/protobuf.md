---
id: protobuf
title: "Protobuf Codec Module"
description: "Derive Protocol Buffers (proto3) codecs from a Schema, generate the matching .proto file, and exchange bytes with protoc-generated code."
keywords:
  - "Serialization"
  - "Protocol Buffers"
  - "proto3"
  - ".proto Generation"
  - "ProtobufCodec"
---

`zio-blocks-schema-protobuf` is a **schema-driven Protocol Buffers codec module**. It derives a codec that reads and writes the proto3 binary wire format for any Scala type that has a `Schema`, and it renders the `.proto` file that describes exactly those bytes, so that services in Java, Go, Python or any other language can generate code for the same messages with `protoc`. The module implements the wire format itself, has no dependency besides `zio-blocks-schema`, and runs on the JVM and on Scala.js. Core types: `ProtobufFormat`, `ProtobufCodec`, `ProtobufCodecDeriver`.

The three types have this shape:

```scala
object ProtobufFormat extends BinaryFormat("application/protobuf", ProtobufCodecDeriver)

abstract class ProtobufCodec[A] private[protobuf] () extends BinaryCodec[A] {
  def decode(input: Array[Byte]): Either[SchemaError, A]
  def decode(input: ByteBuffer): Either[SchemaError, A]
  def encode(value: A): Array[Byte]
  def encode(value: A, output: ByteBuffer): Unit
  def protoFile(packageName: String): String
}

object ProtobufCodec {
  val int32Codec, sint32Codec, uint32Codec, fixed32Codec, sfixed32Codec: ProtobufCodec[Int]
  val int64Codec, sint64Codec, uint64Codec, fixed64Codec, sfixed64Codec: ProtobufCodec[Long]
}

object ProtobufCodecDeriver extends Deriver[ProtobufCodec]
```

Only this module creates `ProtobufCodec` instances. Custom representations go through `Schema#transform` and the derivation overrides of `ProtobufCodecDeriver`, which this page shows.

## Motivation

Protocol Buffers is the wire format of gRPC and of many service APIs and event pipelines. Usually a team writes the `.proto` file first and generates classes from it in every language. A Scala service that already describes its data as case classes and sealed traits then keeps two descriptions of the same messages, and nothing checks that they agree. With this module the Scala type is the one description: the codec is derived from its `Schema`, and `ProtobufCodec#protoFile` renders the `.proto` file from the same codec that writes the bytes, so the file cannot drift from them. Field numbers follow declaration order and can be pinned with a modifier, which keeps the bytes stable while the Scala type evolves.

## Installation

Add the module to your `build.sbt`:

```sbt
// ZIO Blocks schema protobuf module
libraryDependencies += "dev.zio" %% "zio-blocks-schema-protobuf" % "@VERSION@"
```

For Scala.js, use `%%%` instead of `%%`:

```sbt
// ZIO Blocks schema protobuf module
libraryDependencies += "dev.zio" %%% "zio-blocks-schema-protobuf" % "@VERSION@"
```

Supported Scala versions: 3.9.x and 3.10.x. On Scala 3.10 and newer, use the `zio-blocks-next-schema-protobuf` module instead and add `scalacOptions += "-experimental"`, as [How to Add ZIO Blocks to Your Build](../../../getting-started/installation.md) explains.

## Quick Start

We derive a codec for a record with `Schema#derive` and `ProtobufFormat`, and define two small helpers that this page uses to show bytes as hex:

```scala mdoc:silent
import zio.blocks.schema._
import zio.blocks.schema.protobuf._

case class Reading(sensor: String, celsius: Double)

object Reading {
  implicit val schema: Schema[Reading] = Schema.derived
}

val codec: ProtobufCodec[Reading] = Schema[Reading].derive(ProtobufFormat)

val bytes = codec.encode(Reading("greenhouse-1", 21.5))

def hex(bytes: Array[Byte]): String = bytes.map(b => f"${b & 0xff}%02x").mkString(" ")

def bytesOf(hex: String): Array[Byte] = hex.split(' ').map(Integer.parseInt(_, 16).toByte)
```

`ProtobufCodec#encode` returns the message's bytes, and `ProtobufCodec#decode` reads them back:

```scala mdoc
println(hex(bytes))
codec.decode(bytes)
```

The record is a message whose fields are numbered from 1 in declaration order. `0a` is the tag of field 1 with the length-delimited wire type, `0c` the length (12), and then come the UTF-8 bytes of `greenhouse-1`. `11` is the tag of field 2 with the 64-bit wire type, followed by the eight little-endian bytes of `21.5`. The bytes carry no field names, only numbers, which is what lets other Protobuf implementations read them with their own names.

## How It Works

The module plugs into the format system of ZIO Blocks Schema like every other codec:

![Codec pipeline: Schema[A] derives a Deriver[XCodec], which builds an XCodec[A] that encodes to and decodes from a ByteBuffer or CharBuffer](./img/codec-pipeline-light.svg#gh-light-mode-only)
![Codec pipeline: Schema[A] derives a Deriver[XCodec], which builds an XCodec[A] that encodes to and decodes from a ByteBuffer or CharBuffer](./img/codec-pipeline-dark.svg#gh-dark-mode-only)

*For Protobuf, the format is `ProtobufFormat`, its deriver `ProtobufCodecDeriver` and the codec a `ProtobufCodec[A]`, which works on bytes.*

A value travels through these steps:

1. A `Schema[A]` describes the type, usually with `Schema.derived`.
2. `Schema#derive(ProtobufFormat)` runs `ProtobufCodecDeriver`, which builds a `ProtobufCodec[A]` and checks every field number, failing with an `IllegalArgumentException` for an invalid one.
3. `ProtobufCodec#encode` writes the value as a proto3 message, and `ProtobufCodec#decode` reads one back as `Either[SchemaError, A]`.
4. `ProtobufCodec#protoFile` renders the `.proto` file of the same codec, from the descriptors that the encoder and decoder use.
5. `protoc` compiles that file for other languages, whose generated classes read and write the same bytes.

Every codec carries a description of its Protobuf type, so derivation overrides such as another integer encoding show up in the generated file automatically.

## Generating the .proto File

`ProtobufCodec#protoFile` renders the proto3 file that describes a codec's bytes, in the package it is given. We model a customer with an optional address, a sealed trait of contacts, a Scala 3 enum and a timestamp, and give `since` the number 10:

```scala mdoc:silent
import java.time.Instant

case class Address(street: String, city: String)

sealed trait Contact
case class Email(address: String) extends Contact
case class Phone(number: String)  extends Contact
case object NoContact             extends Contact

enum Tier {
  case Free, Pro
}

case class Customer(
  id: Long,
  name: String,
  address: Option[Address],
  tags: List[String],
  scores: Map[String, Int],
  contact: Contact,
  tier: Tier,
  @Modifier.config("protobuf.field-id", "10") since: Instant
)

object Customer {
  implicit val schema: Schema[Customer] = Schema.derived
}

val customerCodec = Schema[Customer].derive(ProtobufFormat)
```

Printing the file for the package `shop.v1` shows one definition per type:

```scala mdoc
println(customerCodec.protoFile("shop.v1"))
```

The file starts with the `syntax` line, then the `package` line, then the sorted imports of the well-known types it uses. The message that `ProtobufCodec#encode` writes comes first, and every message and enum it reaches follows at the top level of the file, in the order the fields first refer to them, with no nesting. Fields keep their declaration order and their numbers. A type is written once when all its uses have the same bytes; when a derivation override changes the encoding inside one use, that use gets a message of its own, named like any other clash (`Customer` and `Customer2`). The same codec always renders the same text.

The package argument is written as given. It must be identifiers (ASCII letters, digits and `_`, not starting with a digit) separated by dots, and an empty string leaves out the `package` line. `google.protobuf` and every package inside it are rejected, because the file imports Google's well-known types from there. Invalid names fail with an `IllegalArgumentException`:

```scala mdoc
List("shop..v1", "google.protobuf", "google.protobuf.v1").foreach { packageName =>
  println(scala.util.Try(customerCodec.protoFile(packageName)).failed.get.getMessage)
}
```

## Naming Rules

Names in a `.proto` file matter for generated code and for the Protobuf JSON mapping, never for the binary format, so the renderer normalizes them to what protoc accepts and resolves the names that would clash.

### Names of Types and Fields

Each kind of definition takes its name from the Scala type or member it describes:

| Definition         | Name                                                                             | Example                                                          |
| ------------------ | -------------------------------------------------------------------------------- | ---------------------------------------------------------------- |
| Message or enum    | the type's simple name followed by its type arguments' names                     | `Box[Int]` is `BoxInt`, `Map[String, Point]` is `MapStringPoint` |
| Wrapper message    | the wrapped type's name followed by `Value`                                      | `OptionIntValue` holds an `Option[Int]`                          |
| Declared map entry | the map type's name followed by `Entry`                                          | `MapDoubleStringEntry`                                           |
| Field              | the Scala name in `snake_case`                                                   | `shippedAt` is `shipped_at`                                      |
| `oneof` member     | the case name in `snake_case`, after its last `.`                                | `NoContact` is `no_contact`                                      |
| Enum value         | the enum's name in upper snake case, `_`, then the case name in upper snake case | `Tier.Free` is `TIER_FREE`                                       |

Characters outside ASCII letters, digits and `_` are dropped from type names and replaced by `_` in field names. A type name that starts with a digit gets the prefix `T`, and a field name the prefix `_`. A field, `oneof` member or enum value whose name has no letter or digit left, such as a case named `+`, is named `field_` followed by its number, with `neg_` in front of the digits of a negative number, so the enum value numbered -1 of an enum `Op` is `OP_FIELD_NEG_1`. The cases of a union type such as `Int | String` are named by their full type names, so its members are `string` and `int`. Google's types are written with a leading dot, such as `.google.protobuf.Timestamp` (see [Interop With Other Protobuf Implementations](#interop-with-other-protobuf-implementations)), and the file's own types are unqualified.

### Name Clashes

A name that protoc would reject gets a suffix. A message or enum whose name is taken, by another type or by an enum value, gets `2`, `3` and so on, and an enum's values take their prefix from its final name, so a second enum `Tier` gives `Tier2` with `TIER2_FREE`. A field takes `_2`, `_3` and so on when its name equals an earlier field's name, when its default JSON name clashes (`foo_bar` and `foo__bar`, or `a_1` and `a1`), or when it is `value` in a `oneof` message. An enum value takes `_2`, `_3` and so on when its name is taken in the file, or when protoc would treat it as equal to an earlier value of its enum after stripping the enum's prefix and ignoring case and underscores.

`map<K, V>` fields need one more rule: protoc creates a message type for each of them inside the containing message, named after the field (`cache` gives `CacheEntry`). Two map fields whose entry types would get the same name, such as `foo` and `_foo`, clash, and an entry type also hides a top-level type of the same name from every field of its message. A record with a field `cache` of type `Map[String, CacheEntry]` would refer to the hidden type, so the field becomes `cache_2`:

```scala mdoc:silent
case class CacheEntry(hits: Int)
case class Cache(cache: Map[String, CacheEntry])

object Cache {
  implicit val schema: Schema[Cache] = Schema.derived
}

val cacheCodec = Schema[Cache].derive(ProtobufFormat)
```

The file and the bytes of one entry show that only the name changes:

```scala mdoc
println(cacheCodec.protoFile("shop.v1"))
println(hex(cacheCodec.encode(Cache(Map("a" -> CacheEntry(3))))))
```

The field keeps the number 1, and the bytes are the same whatever the field is called: a suffix never changes the wire format.

## Type Mapping

Each Scala type has a fixed Protobuf type, and the containing message decides how it is written. This section lists the mapping of every kind of type.

### Primitive Types

A record with one field of most primitive types shows their Protobuf types and the imports the well-known types need:

```scala mdoc:silent
import java.time.{DayOfWeek, Duration, LocalDate}
import java.util.UUID

case class Primitives(
  flag: Boolean,
  level: Byte,
  count: Int,
  total: Long,
  ratio: Float,
  amount: Double,
  initial: Char,
  name: String,
  big: BigInt,
  price: BigDecimal,
  day: DayOfWeek,
  at: Instant,
  took: Duration,
  date: LocalDate,
  id: UUID,
  marker: Unit
)

object Primitives {
  implicit val schema: Schema[Primitives] = Schema.derived
}
```

Printing its file:

```scala mdoc
println(Schema[Primitives].derive(ProtobufFormat).protoFile("shop.v1"))
```

The table lists every primitive type. "Zero value" is the proto3 default, which an encoder leaves out of a field; a type with no zero value is always written:

| Scala type                                                                                                                    | Protobuf type               | Zero value   | Notes                                                                                               |
| ----------------------------------------------------------------------------------------------------------------------------- | --------------------------- | ------------ | --------------------------------------------------------------------------------------------------- |
| `Boolean`                                                                                                                     | `bool`                      | `false`      | any non-zero varint reads as `true`                                                                 |
| `Byte`, `Short`                                                                                                               | `int32`                     | `0`          | decoding checks the range                                                                           |
| `Int`                                                                                                                         | `int32`                     | `0`          | a negative value takes 10 bytes; see [Integer Encodings](#integer-encodings)                        |
| `Long`                                                                                                                        | `int64`                     | `0`          | see [Integer Encodings](#integer-encodings)                                                         |
| `Float`, `Double`                                                                                                             | `float`, `double`           | `+0.0`       | `-0.0` is written; NaN payloads are kept (see [Limitations](#limitations))                          |
| `Char`                                                                                                                        | `uint32`                    | code unit 0  | the UTF-16 code unit, lone surrogates included; decoding rejects values above 65535                 |
| `String`                                                                                                                      | `string`                    | `""`         | UTF-8; a lone surrogate is written as `?`                                                           |
| `BigInt`                                                                                                                      | `string`                    | none         | decimal digits; decoding accepts at most 307 digits                                                 |
| `BigDecimal`                                                                                                                  | `string`                    | none         | `java.math.BigDecimal#toString`; decoding accepts at most 307 digits and a scale from -6177 to 6177 |
| `Unit`                                                                                                                        | `google.protobuf.Empty`     | none         | always written                                                                                      |
| `Instant`                                                                                                                     | `google.protobuf.Timestamp` | none         | always written: seconds and nanos                                                                   |
| `Duration`                                                                                                                    | `google.protobuf.Duration`  | none         | always written: seconds and nanos, which take the sign of the seconds                               |
| `DayOfWeek`, `Month`                                                                                                          | `int32`                     | none         | 1 (Monday) to 7, and 1 (January) to 12                                                              |
| `Year`                                                                                                                        | `int32`                     | `Year.of(0)` |                                                                                                     |
| `ZoneOffset`                                                                                                                  | `int32`                     | `UTC`        | the total seconds                                                                                   |
| `LocalDate`, `LocalDateTime`, `LocalTime`, `OffsetDateTime`, `OffsetTime`, `ZonedDateTime`, `MonthDay`, `Period`, `YearMonth` | `string`                    | none         | ISO-8601 text, as the JSON codec writes it                                                          |
| `ZoneId`                                                                                                                      | `string`                    | none         | the zone id                                                                                         |
| `Currency`                                                                                                                    | `string`                    | none         | the ISO 4217 code                                                                                   |
| `UUID`                                                                                                                        | `string`                    | none         | the 36-character form                                                                               |

Dates and decimals are strings because the Google types for them (`google.type.Date`, `google.type.Decimal`) are not well-known types: they need the googleapis files, which most protobuf runtimes do not ship.

### Top-Level Values

A record, a sealed trait with case classes, an `Either` and a `DynamicValue` are messages of their own, and `ProtobufCodec#encode` writes such a value as that message. Any other value, such as an `Int`, an enum value, an `Option` or a `List`, is written as a wrapper message with one field, `value = 1`, named after its type:

```scala mdoc
println(hex(Schema[Int].derive(ProtobufFormat).encode(150)))
println(hex(Schema[Option[Int]].derive(ProtobufFormat).encode(Some(0))))
println(hex(Schema[List[Int]].derive(ProtobufFormat).encode(List(1, 2, 3))))
println(Schema[List[Int]].derive(ProtobufFormat).protoFile("shop.v1"))
```

So some top-level values have exactly the bytes of a Google wrapper type, and a service that uses that type reads them:

| Schema                | Same bytes as                 |
| --------------------- | ----------------------------- |
| `Schema[Int]`         | `google.protobuf.Int32Value`  |
| `Schema[Long]`        | `google.protobuf.Int64Value`  |
| `Schema[String]`      | `google.protobuf.StringValue` |
| `Schema[Boolean]`     | `google.protobuf.BoolValue`   |
| `Schema[Float]`       | `google.protobuf.FloatValue`  |
| `Schema[Double]`      | `google.protobuf.DoubleValue` |
| `Schema[Chunk[Byte]]` | `google.protobuf.BytesValue`  |
| `Schema[Char]`        | `google.protobuf.UInt32Value` |

A message has no terminator, so `ProtobufCodec#decode` reads its whole input, and an empty input decodes like a message whose fields are all absent ([Absent Fields](#absent-fields)).

### Records and Presence

A record field's kind decides how it is declared and when it is written:

| Field                                 | Declared as                                 | Written when                     |
| ------------------------------------- | ------------------------------------------- | -------------------------------- |
| a primitive or enum with a zero value | `T name = N;`                               | the value is not the zero value  |
| a primitive without a zero value      | `T name = N;`                               | always                           |
| a record, variant or well-known type  | `T name = N;`                               | always                           |
| an `Option` or `Maybe`                | `optional T name = N;`                      | the value is `Some` or `Present` |
| a sequence                            | `repeated T name = N;`                      | the sequence is not empty        |
| a map                                 | `map<K, V> name = N;` or a `repeated` entry | the map is not empty             |

Fields are written in increasing field-number order, as protobuf-java writes them. A record whose fields all hold zero values encodes to no bytes, and a `Float` or `Double` is left out only when its raw bits are 0, so `-0.0` is written:

```scala mdoc
codec.encode(Reading("", 0.0)).length
println(hex(codec.encode(Reading("", -0.0))))
```

### Options

An `Option` or a `Maybe` field is a proto3 `optional` field: `None` and `Absent` leave it out, and `Some` writes it, also `Some(0)`, so the two stay distinct on the wire.

### Sequences and Bytes

A sequence is a `repeated` field. Its elements are packed into one length-delimited record when they are written as numbers, such as `Int`, `Double`, `Boolean`, `Char`, `DayOfWeek` and enum values, and decoding accepts packed and unpacked elements in any mix. A sequence of `Byte`, such as `Array[Byte]`, `Chunk[Byte]` or `IArray[Byte]`, is the scalar `bytes` instead.

### Maps

A map whose key is written as an integer, a `bool` or a `string` is a `map<K, V>` field. That covers keys of type `Boolean`, `Byte`, `Short`, `Int`, `Long`, `Char`, `DayOfWeek`, `Month`, `Year`, `ZoneOffset`, every type written as a `string` (`String`, `BigInt`, `BigDecimal`, `UUID`, `Currency`, `ZoneId` and the string-typed `java.time` types), the integer encodings and newtypes over any of them. Any other key, such as a `Double`, an enum or a record, gives a `repeated` field of entry messages with the fields `key = 1` and `value = 2`, named after the map type, such as `MapDoubleStringEntry`. A `map<K, V>` entry always carries its key and value, as protobuf-java writes them, while a declared entry is an ordinary message that leaves out zero values. A later entry with an equal key replaces the earlier one when decoding.

### Variants, Enums and Either

`ProtobufCodecDeriver` turns a variant into one of three shapes:

- An `Either[A, B]` is a message with `oneof value` holding `left = 1` and `right = 2`, named after its type arguments, such as `EitherIntString`.
- A variant whose cases are all objects, such as a Scala 3 enum without parameters or a sealed trait of case objects, is a proto3 `enum`. Nested enumerations are flattened depth-first into one enum, and its values are numbered from 0 in that order. Decoding an unknown number fails, because Scala enumerations are closed.
- Any other variant, such as a sealed trait with case classes or a union type, is a message with one `oneof value` and a member per case, numbered from 1 in declaration order. A case object is an empty message, and a nested variant is a member whose type is that variant's message or enum.

A `oneof` member is written whenever it is the value's case, zero or not, as protobuf-java writes it. So `Left(0)` and the empty case `NoContact` are both written, while the enum value `Tier.Free`, number 0, is left out of its wrapper's `value` field like any other zero value:

```scala mdoc
println(hex(Schema[Either[Int, String]].derive(ProtobufFormat).encode(Left(0))))
println(hex(Schema.derived[Contact].derive(ProtobufFormat).encode(NoContact)))
Schema.derived[Tier].derive(ProtobufFormat).encode(Tier.Free).length
println(hex(Schema.derived[Tier].derive(ProtobufFormat).encode(Tier.Pro)))
```

### Values That proto3 Cannot Hold Directly

In proto3, only a scalar, an enum or a message can be the element of `optional` and `repeated`, a map key or value, or a `oneof` member. When the value in such a position is itself an `Option`, a sequence or a map, the deriver wraps it in a message with one field, `value = 1`, named after its type. A record that needs every kind of wrapper shows them:

```scala mdoc:silent
case class Survey(
  rating: Option[Option[Int]],
  answers: List[Option[Int]],
  scoresByName: Map[String, List[Int]],
  labelsByWeight: Map[Double, String]
)

object Survey {
  implicit val schema: Schema[Survey] = Schema.derived
}
```

Printing its file:

```scala mdoc
println(Schema[Survey].derive(ProtobufFormat).protoFile("shop.v1"))
```

Every one of these shapes round-trips without loss: `None` is absent and `Some(None)` is an empty `OptionIntValue`, and an `Option[List[Int]]` tells `Some(Nil)` from `None` the same way. Recursive types become recursive messages, which proto3 allows.

### Wrappers and Newtypes

A wrapper, such as a newtype or a schema made with `Schema#transform`, is transparent: the codec writes the wrapped value with its Protobuf type and presence, and the `.proto` file shows the wrapped type. A wrapping function that rejects a decoded value fails the decode with `.wrapped` in the path.

### DynamicValue

A `DynamicValue` is written as a fixed family of messages, which the file contains whenever a codec uses it. The `oneof value` of `DynamicValue` has one member per primitive type, numbered 1 to 30 in the order of `PrimitiveValue#typeIndex`, then `record_value = 31`, `variant_value = 32`, `sequence_value = 33`, `map_value = 34` and `null_value = 35`:

```scala mdoc
println(Schema[DynamicValue].derive(ProtobufFormat).protoFile("shop.v1"))
```

Records, sequences and maps keep the order and the duplicates of their fields, elements and entries, so the family is lossless within the nesting limit, except for strings with lone surrogates. Each record field or map entry takes three levels of nesting and each sequence element or variant value two, which [Limitations](#limitations) counts against the limit. The schema module builds several of its own schemas on `DynamicValue`, such as `Schema[DynamicSchema]` and the schema of `TypeId`, so they go through this family too.

### Well-Known Types

The codec uses three of Google's well-known types: `google.protobuf.Timestamp` for `Instant`, `google.protobuf.Duration` for `Duration`, and `google.protobuf.Empty` for `Unit` and for the unit and null cases of `DynamicValue`. The generated file imports them from `google/protobuf/*.proto`. It uses no other well-known type: an `Option` is an `optional` field rather than a Google wrapper type, and `google.protobuf.Struct` and `Value` would lose information for a `DynamicValue`.

## Field Numbers

Field numbers are what the wire format carries, so they decide which bytes old and new versions of a type can read. The deriver gives every field and case a default number, takes others from a modifier, and checks them all.

### Numbering Fields and Cases

A record field's number is its position in declaration order plus one, and a `oneof` case's number is its position plus one. `@Modifier.config("protobuf.field-id", "N")` on a field or a case gives it the number `N` instead. Numbers stay fixed while you rename fields or add them at the end, and pinning them lets you reorder or remove fields without breaking readers of older bytes:

```scala mdoc:silent
import zio.blocks.typeid.TypeId

case class Order(
  id: Long,
  @Modifier.config("protobuf.field-id", "5") note: String,
  total: Double
)

object Order {
  implicit val schema: Schema[Order] = Schema.derived
}

case class Invoice(id: Long, amount: Double)

object Invoice {
  implicit val schema: Schema[Invoice] = Schema.derived
}

val invoiceCodec = Schema[Invoice]
  .deriving(ProtobufCodecDeriver)
  .modifier(TypeId.of[Invoice], "amount", Modifier.config("protobuf.field-id", "7"))
  .derive
```

`Order` numbers `note` with an annotation, and `invoiceCodec` numbers `amount` without touching `Invoice`, by naming the parent type and the field:

```scala mdoc
println(Schema[Order].derive(ProtobufFormat).protoFile("shop.v1"))
println(invoiceCodec.protoFile("billing.v1"))
```

`ProtobufCodecDeriver.withModifier(TypeId.of[Invoice], "amount", Modifier.config("protobuf.field-id", "7"))` gives the same result as a deriver to pass to `Schema#derive`. Both forms put the key on the field's term, in front of its annotations, so an override wins over an annotation. For a variant case, the codec reads the key from the case's term first, where these overrides go, and then from the case's own schema.

Put `protobuf.field-id` on fields and cases, never on a type: the codec ignores the key on a record type or a field's type. `DerivationBuilder#modifier(optic, Modifier.config(...))` therefore cannot number a field, because it attaches a `Modifier.config` to the type at the end of the optic, not to the field; use the form that names the parent type and the field.

:::warning[Scala 3 Enums]
A known bug in schema 0.0.58 copies a Scala 3 enum's own annotations to each of its cases without parameters, and drops those cases' term-only annotations. `@Modifier.config("protobuf.field-id", "N")` on a case without parameters still numbers it, because the codec falls back to the case's own schema. The same key on the enum type, though, numbers every such case alike: two or more of them fail derivation with the duplicate error below, an enum whose only case is such a case fails unless the number is 0, and a single such case next to cases with parameters silently takes the number.
:::

`Option`, `Maybe` and `Either` have fixed numbers and ignore the key. The codec also ignores the modifiers that other codecs read, such as `Modifier.transient`, `Modifier.rename` and `Modifier.alias`: names are not on the wire, and every field is written.

### Rules and Errors

The deriver checks every number when it builds the codec, so an invalid one fails before any data is written, also on Scala.js, where protoc never runs:

- A field or `oneof` case number goes from 1 to 536870911, outside the range 19000 to 19999 that Protobuf reserves, and is unique within its message.
- An enum value number can be any `Int`, unique within the enum, and exactly one value is 0, which proto3 makes the default; the file lists the 0 value first.
- A case of a flattened enumeration that is itself a nested enumeration takes no number: its cases do.

A violation throws an `IllegalArgumentException` from `Schema#derive`, `Schema#getInstance` or `DerivationBuilder#derive`:

```scala mdoc:silent
case class Clash(
  @Modifier.config("protobuf.field-id", "1") left: Int,
  @Modifier.config("protobuf.field-id", "1") right: Int
)

object Clash {
  implicit val schema: Schema[Clash] = Schema.derived
}
```

Deriving its codec fails with the names of both fields:

```scala mdoc
println(scala.util.Try(Schema[Clash].derive(ProtobufFormat)).failed.get.getMessage)
```

The messages name the type with `TypeId#fullName`, which in this page's examples includes the `repl.MdocSession.MdocApp` prefix of the docs build; in your code it is your package. The other checks fail with these messages:

| Problem                          | Message                                                                                                                          |
| -------------------------------- | -------------------------------------------------------------------------------------------------------------------------------- |
| not an integer                   | `Invalid protobuf.field-id "abc" on field id of example.Order: expected an integer`                                              |
| out of range                     | `protobuf.field-id 0 on field id of example.Order is out of range: message field numbers go from 1 to 536870911`                 |
| reserved                         | `protobuf.field-id 19500 on case Email of example.Contact is in the range 19000 to 19999, which Protobuf reserves`               |
| duplicate enum values            | `Cases Red and Blue of enum example.Color both have the number 2`                                                                |
| no enum value 0                  | `Enum example.Status has no case numbered 0, which proto3 requires`                                                              |
| a number on a nested enumeration | `protobuf.field-id on case Warm of enum example.Color is not allowed: Warm is a nested enumeration, so number its cases instead` |

## Integer Encodings

`Int` and `Long` are `int32` and `int64` by default, which take 10 bytes for any negative value. The companion object `ProtobufCodec` has a codec for each of the ten integer encodings: `int32Codec`, `sint32Codec`, `uint32Codec`, `fixed32Codec` and `sfixed32Codec` for `Int`, and `int64Codec`, `sint64Codec`, `uint64Codec`, `fixed64Codec` and `sfixed64Codec` for `Long`. The unsigned and fixed encodings map an `Int` or `Long` to the field's 32 or 64 bits, as protobuf-java does, so `uint32Codec` writes `-1` as 4294967295. You choose an encoding at derivation, in three ways:

- for every occurrence of a type, with `ProtobufCodecDeriver.withInstance[Long](ProtobufCodec.sint64Codec)`;
- for one position, with `DerivationBuilder#instance(optic, codec)`, where the optic can end in `each` for the elements of a sequence and in `eachKey` or `eachValue` for the keys or values of a map;
- for one field of one type, with `DerivationBuilder#instance(TypeId.of[A], "field", codec)`.

A ZigZag `sint64` writes small negative numbers in one or two bytes, and the `.proto` file follows the override:

```scala mdoc:silent
case class Delta(change: Long)

object Delta {
  implicit val schema: Schema[Delta] = Schema.derived
}

val zigZag = Schema[Delta].derive(ProtobufCodecDeriver.withInstance[Long](ProtobufCodec.sint64Codec))
```

Comparing it with the default `int64`:

```scala mdoc
println(hex(zigZag.encode(Delta(-2))))
println(hex(Schema[Delta].derive(ProtobufFormat).encode(Delta(-2))))
println(zigZag.protoFile("shop.v1"))
```

Optics choose encodings inside collections. `Stats` encodes its samples as `sint32`, its map keys as `fixed32` and its map values as `uint32`:

```scala mdoc:silent
case class Stats(samples: List[Int], countsById: Map[Int, Int])

object Stats extends CompanionOptics[Stats] {
  implicit val schema: Schema[Stats] = Schema.derived

  val samples: Traversal[Stats, Int] = $(_.samples.each)
  val ids: Traversal[Stats, Int]     = $(_.countsById.eachKey)
  val counts: Traversal[Stats, Int]  = $(_.countsById.eachValue)
}

val statsCodec = Schema[Stats]
  .deriving(ProtobufCodecDeriver)
  .instance(Stats.samples, ProtobufCodec.sint32Codec)
  .instance(Stats.ids, ProtobufCodec.fixed32Codec)
  .instance(Stats.counts, ProtobufCodec.uint32Codec)
  .derive
```

The generated file shows each encoding where it applies:

```scala mdoc
println(statsCodec.protoFile("shop.v1"))
```

`Byte`, `Short` and `Char` have one encoding each.

## Decoding Rules

The decoder follows proto3 and protobuf-java, so it reads what other implementations write: fields in any order, unknown fields, packed or unpacked repeated fields and repeated occurrences of one field.

### Unknown Fields and Groups

A field with an unknown number is skipped by its wire type, and so is a known number with an unexpected wire type, as protobuf-java treats it as unknown. Unknown groups are skipped up to their end tag. Skipped fields are dropped: decoding and encoding again does not carry them.

### Absent Fields

A field that is not in the input gets a value by its kind:

| Field                                                                        | Value when absent                                                                             |
| ---------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------- |
| an `Option` or `Maybe`                                                       | `None` or `Absent`                                                                            |
| a sequence, bytes or a map                                                   | empty                                                                                         |
| a primitive or enum with a zero value                                        | the zero value; a Scala default is not used, because the encoder leaves zeros out             |
| a record, a wrapper message or a well-known type                             | the field's Scala default, or else the message decoded from no bytes, such as `Instant.EPOCH` |
| a variant, an `Either`, a `DynamicValue` or a primitive without a zero value | the field's Scala default, or else decoding fails with `Missing field number N`               |

An empty input decodes as a message whose fields are all absent, so a `Reading` comes back with its zero values, while a `Customer` fails, because its `contact` is a variant without a default:

```scala mdoc
codec.decode(Array.emptyByteArray)
customerCodec.decode(Array.emptyByteArray).left.map(_.getMessage)
```

A message field that producers may leave out is best declared as an `Option` or given a Scala default, as [Limitations](#limitations) explains.

### Repeated Occurrences and Merging

A field can occur several times in one message. For a primitive, an enum or a primitive `oneof` member the last occurrence wins, repeated fields and maps are appended (a later map key replaces an earlier one), and a later `oneof` case replaces an earlier one. Occurrences of a message field are merged, as protobuf merges them:

```scala mdoc:silent
case class Shipment(to: Address)

object Shipment {
  implicit val schema: Schema[Shipment] = Schema.derived
}
```

The first occurrence of `to` sets the street and the second the city, and an unknown field 9 in front is skipped:

```scala mdoc
Schema[Shipment].derive(ProtobufFormat).decode(bytesOf("48 01 0a 03 0a 01 61 0a 03 12 01 62"))
codec.decode(bytesOf("0a 01 61 0a 01 62"))
```

Each message field is decoded once, after its parent's other fields, from all its occurrences in order, so merging takes time linear in the input.

### Nesting Limit

Decoding allows 100 levels of nested messages. The top-level message is level 0, and each embedded message adds one, including wrapper messages, map entries and well-known types, as does each unknown group. Level 101 fails with `Message nesting exceeds 100 levels`, at the path of the message that would go deeper. protobuf-java has the same default limit, so a message that decodes here also parses there. A recursive record such as `case class Node(next: Option[Node])` decodes with up to 100 nested `Some`s.

## Error Handling

`ProtobufCodec#decode` returns `Left` with a `SchemaError` for the first problem it finds, rendered as `<message> at: <path>`, where the path leads to the value that failed (`.` for the top-level message). A record field adds `.name` to the path, a case `.when[Case]` (`.when[Some]`, `.when[Left]` and `.when[Right]` for `Option` and `Either`), a sequence element or a map entry `.at(i)`, the value of a map entry whose key came first `.atKey(k)`, and the inside of a wrapper `.wrapped`. An error inside a `DynamicValue` has the path of the `DynamicValue` itself, because a field's name can arrive after its value. Truncated bytes, invalid UTF-8 and an unknown enum number fail like this:

```scala mdoc
codec.decode(bytes.dropRight(1)).left.map(_.getMessage)
codec.decode(bytesOf("0a 02 c3 28")).left.map(_.getMessage)
Schema.derived[Tier].derive(ProtobufFormat).decode(bytesOf("08 07")).left.map(_.getMessage)
```

The module's own decoding messages are these:

- wire level: `Unexpected end of input`, `Malformed varint`, `Invalid tag 0`, `Invalid wire type 6 in tag 46`, `Unexpected end-group tag 12`, `End-group tag 20 does not match start-group tag 11`, `Length 4000 exceeds the 12 remaining bytes`, `Invalid UTF-8 in string`, `Packed fixed32 field length 7 is not a multiple of 4` and `Message nesting exceeds 100 levels`;
- values: `Expected a value from -128 to 127, got 300` (and from -32768 to 32767 for a `Short`), `Expected a char code from 0 to 65535, got 70000`, `Expected a BigInt with at most 307 digits, got 400`, `Expected a BigDecimal with at most 307 digits and a scale from -6177 to 6177` and `Unknown value 7 of enum example.Status`;
- structure: `No case of example.Payment is set`, for a `oneof` message without a case, and `Missing field number 7`.

Other values are checked by the call that builds them, such as `java.util.UUID.fromString`, `java.time.ZoneId.of`, `java.util.Currency.getInstance` or `java.time.DayOfWeek.of`, and the decoder reports that call's message at the value's path, or `<class>: (no message)` when it has none. Those messages come from the JDK or from the Scala.js libraries, and they differ between the two and between JDK releases.

Encoding and generating fail differently. `ProtobufCodec#encode` does not validate the value, and throws only what the schema's bindings throw. `ProtobufCodec#encode(value, buffer)` encodes the whole value first, so a buffer with too little room throws `BufferOverflowException` and stays unchanged. Derivation and `ProtobufCodec#protoFile` throw an `IllegalArgumentException` for an invalid field number or package name.

## Limitations

The module has these limitations, each covered by its tests:

- **Nesting.** Decoding stops at 100 levels of nested messages and groups, while `ProtobufCodec#encode` does not check the limit, so a deeper value encodes and then fails to decode.
- **`DynamicValue` depth.** Each record field or map entry of a `DynamicValue` takes three levels and each sequence element or variant value two, so a top-level `DynamicValue` holds at most 33 nested records or maps, or 50 nested sequences or variants.
- **Big numbers.** A `BigInt` or `BigDecimal` with more than 307 digits, or a `BigDecimal` whose scale is outside -6177 to 6177, encodes but does not decode, because decoding applies the JSON reader's limits.
- **Lone surrogates.** A `String` with a lone surrogate is written with `?` in its place, as protobuf-java writes it, so it does not round-trip. A `Char` keeps it.
- **Unknown fields.** Decoding drops unknown fields, so a decode and an encode do not preserve them.
- **Superseded `oneof` cases.** When a later occurrence sets another `oneof` case, an earlier message member is never decoded, so invalid bytes inside it are not reported, while protobuf-java rejects them.
- **Absent message fields.** Each absent message field that has no Scala default decodes to a value of its own, built from no bytes, so the work per input byte multiplies with nesting.

Three of these show in a round trip. `nested` wraps an `Int` in a number of `DynamicValue` records, and the other two codecs read and write a `BigInt` and a `String`:

```scala mdoc:silent
def nested(records: Int): DynamicValue =
  (1 to records).foldLeft[DynamicValue](DynamicValue.Primitive(PrimitiveValue.Int(1))) { (inner, _) =>
    DynamicValue.Record("r" -> inner)
  }

val dynamicCodec = Schema[DynamicValue].derive(ProtobufFormat)
val bigCodec     = Schema[BigInt].derive(ProtobufFormat)
val stringCodec  = Schema[String].derive(ProtobufFormat)
```

Each record field of a `DynamicValue` takes three levels, so 33 nested records decode and 34 fail, at the path of the `DynamicValue`. A `BigInt` of 400 digits encodes and fails to decode, and a lone surrogate comes back as `?`:

```scala mdoc
dynamicCodec.decode(dynamicCodec.encode(nested(33))) == Right(nested(33))
dynamicCodec.decode(dynamicCodec.encode(nested(34))).left.map(_.getMessage)
bigCodec.decode(bigCodec.encode(BigInt("9" * 400))).left.map(_.getMessage)
stringCodec.decode(stringCodec.encode(s"a${0xd800.toChar}b"))
```

`Schema[DynamicSchema]` reaches the limit quickly, because a serialized schema is deeply nested. These are the levels that the `DynamicSchema` of a type needs, measured with the `DynamicSchema` layout of zio-blocks-schema 0.0.58:

| Type                                                                             | Levels | Decodes                                                                            |
| -------------------------------------------------------------------------------- | ------ | ---------------------------------------------------------------------------------- |
| `Int`                                                                            | 14     | yes                                                                                |
| `List[Int]`                                                                      | 22     | yes                                                                                |
| `Address(street: String, city: String)`                                          | 41     | yes                                                                                |
| `Customer(id: Long, name: String, address: Option[Address], tags: List[String])` | 71     | yes                                                                                |
| `Order(customer: Customer, lines: List[Line])`, `Line(sku: String, qty: Int)`    | 81     | yes                                                                                |
| `Option[Order]`                                                                  | 101    | no: `encode` succeeds and `decode` fails with `Message nesting exceeds 100 levels` |

The zero-byte rule of [Absent Fields](#absent-fields) multiplies with fan-out. With `Leaf(v: Int)`, `C(a: Leaf, b: Leaf, c: Leaf, d: Leaf)`, a `B` with four `C` fields and an `A` with four `B` fields, the empty input decodes as `A` to 85 records (1 + 4 + 16 + 64), and in a `List[A]` every two-byte element `0a 00` builds 85 more. protobuf-java returns a shared default instance for an unset message field instead. Declare message fields that producers may leave out as `Option`s, which decode to `None`, or give them Scala defaults, which the deriver reads once.

NaN payloads are kept. On the JVM the codec keeps every bit of a `Float` or `Double` NaN, quiet or signaling, in every position, and protobuf-java writes the same bytes back. On Scala.js the module's tests, with Scala.js 1.23.0 on Node 26.15.0, 24.12.0 and 24.24.0, show the same in every position with one difference: a signaling `Float` NaN becomes quiet (`0x7f800001` decodes and encodes as `0x7fc00001`), because Scala.js holds a `Float` in a JavaScript number, while a signaling `Double` keeps every bit. ECMAScript lets an engine write any NaN encoding into a typed array, so other JavaScript engines may differ. Two things change a NaN on Scala.js before the codec sees it: with its optimizer on, Scala.js folds a constant such as `java.lang.Float.intBitsToFloat(0x7fc00001)` to the canonical NaN at link time, and V8 makes a signaling `Double` quiet when it passes through a JavaScript array, as the arguments of `Array(x)`, `Vector(x)` and `Chunk(x)` do.

## Interop With Other Protobuf Implementations

The generated file is ordinary proto3, and the module's tests compile every shape it generates with protoc 4.37.0 and check the bytes against protobuf-java 4.37.0 in both directions. To use it from Java, write the text of `ProtobufCodec#protoFile` to a file, such as `shop.proto`, and compile it:

```shell
protoc --proto_path=. --java_out=gen shop.proto
```

The protoc release archives on GitHub ship the well-known types next to the binary (in `include/`). The bare binary from Maven Central does not, so it needs another `--proto_path` that contains `google/protobuf/timestamp.proto`, `duration.proto` and `empty.proto`, which also ship inside the protobuf-java jar:

```shell
protoc --proto_path=. --proto_path=path/to/well-known-types --java_out=gen shop.proto
```

The generated classes then read the codec's bytes and write bytes the codec reads:

```java
shop.v1.Shop.Customer customer = shop.v1.Shop.Customer.parseFrom(bytes);
byte[] again = customer.toByteArray();
```

The file names Google's types with a leading dot, such as `.google.protobuf.Timestamp`. Without the dot, protoc resolves the first segment against the enclosing packages, so in a package such as `com.google.shop` it would look for `com.google.protobuf.Timestamp` and fail. protobuf's own descriptor printer writes them the same way.

To match a `.proto` file that already exists, match its field numbers with `protobuf.field-id` and its integer types with the encodings of [Integer Encodings](#integer-encodings). Field and type names can differ, because only numbers and wire types are on the wire. The module was not designed to read bytes written by ZIO Schema's `zio-schema-protobuf`.
