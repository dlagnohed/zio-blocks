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

import zio.blocks.schema.codec.BinaryFormat

/**
 * The Protocol Buffers (proto3) format: pass it to `Schema#derive` to get a
 * [[ProtobufCodec]] for any type that has a schema. The codec implements the
 * Protobuf wire format itself, with no dependency besides the schema module.
 * The format's MIME type is `application/protobuf`, and its deriver is
 * [[ProtobufCodecDeriver]].
 *
 * A record is written as a message whose fields are numbered from 1 in
 * declaration order; `@Modifier.config("protobuf.field-id", "5")` on a field
 * gives it another number. [[ProtobufCodecDeriver]] lists the layout of every
 * kind of type.
 *
 * {{{
 * import zio.blocks.schema._
 *
 * case class Reading(sensor: String, celsius: Double)
 * object Reading {
 *   implicit val schema: Schema[Reading] = Schema.derived
 * }
 *
 * val codec: ProtobufCodec[Reading] = Schema[Reading].derive(ProtobufFormat)
 * val bytes = codec.encode(Reading("greenhouse-1", 21.5))
 *
 * bytes.length        // 23
 * codec.decode(bytes) // Right(Reading(greenhouse-1,21.5))
 *
 * val mimeType = ProtobufFormat.mimeType // application/protobuf
 * }}}
 *
 * @see
 *   [[https://zioblocks.com/reference/schema/built-in-codecs/protobuf/ Protobuf]]
 */
object ProtobufFormat extends BinaryFormat("application/protobuf", ProtobufCodecDeriver)
