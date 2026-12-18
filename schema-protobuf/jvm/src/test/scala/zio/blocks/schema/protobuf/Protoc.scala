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

import com.google.protobuf.DescriptorProtos.FileDescriptorSet
import com.google.protobuf.Descriptors.{Descriptor, DescriptorValidationException, FileDescriptor}
import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Comparator
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}
import scala.jdk.CollectionConverters._

/**
 * Runs Google's protoc, which the build resolves for this machine, on generated
 * `.proto` texts and returns protobuf-java's descriptors of them. Every failure
 * is an `AssertionError` that says what went wrong. Results are cached by text,
 * and each compile has its own temporary directory, so tests can call it in
 * parallel (from `ZIO.attemptBlocking`).
 */
private[protobuf] object Protoc {
  private[this] val compiled = new ConcurrentHashMap[String, FileDescriptor]

  private[this] val wellKnownProtos = List("timestamp.proto", "duration.proto", "empty.proto")

  /**
   * Compiles `protoText` as `generated.proto` and returns protobuf-java's
   * descriptor of it.
   */
  def compile(protoText: String): FileDescriptor = {
    val cached = compiled.get(protoText)
    if (cached ne null) cached
    else {
      val descriptor = run(protoText)
      compiled.putIfAbsent(protoText, descriptor)
      descriptor
    }
  }

  /**
   * The root message of `protoText`: the first message, as section 8.1 orders
   * them.
   */
  def rootMessage(protoText: String): Descriptor = compile(protoText).getMessageTypes.get(0)

  private[this] def protocPath(): String = {
    val in = getClass.getResourceAsStream("/zio/blocks/schema/protobuf/protoc-path.txt")
    if (in eq null) {
      throw new AssertionError(
        "protoc-path.txt is not on the test classpath: run the tests with sbt, which generates it"
      )
    }
    val path =
      try new String(in.readAllBytes(), UTF_8).trim
      finally in.close()
    if (path.isEmpty) {
      throw new AssertionError(
        s"Maven Central has no protoc binary for ${System.getProperty("os.name")} ${System.getProperty("os.arch")} " +
          "at BuildHelper.ProtobufVersion, so the protoc tests cannot run on this machine"
      )
    }
    path
  }

  private[this] def run(protoText: String): FileDescriptor = {
    val protoc = protocPath()
    val dir    = Files.createTempDirectory("zio-blocks-protoc")
    try {
      val src = Files.createDirectories(dir.resolve("src"))
      Files.write(src.resolve("generated.proto"), protoText.getBytes(UTF_8))
      val include = Files.createDirectories(dir.resolve("include").resolve("google").resolve("protobuf"))
      wellKnownProtos.foreach { name =>
        val in = getClass.getResourceAsStream(s"/google/protobuf/$name")
        try Files.copy(in, include.resolve(name))
        finally in.close()
      }
      val log     = dir.resolve("protoc.log")
      val builder = new ProcessBuilder(
        protoc,
        "--fatal_warnings",
        "--include_imports",
        "--descriptor_set_out=out.pb",
        "--proto_path=src",
        "--proto_path=include",
        "src/generated.proto"
      ).directory(dir.toFile).redirectErrorStream(true).redirectOutput(log.toFile)
      val process =
        try builder.start()
        catch {
          case e: IOException => throw new AssertionError(s"Could not run protoc at $protoc: ${e.getMessage}")
        }
      if (!process.waitFor(60, TimeUnit.SECONDS)) {
        process.destroyForcibly()
        throw new AssertionError("protoc did not finish within 60 seconds")
      }
      val output = new String(Files.readAllBytes(log), UTF_8)
      if (process.exitValue != 0 || output.nonEmpty) {
        throw new AssertionError(s"protoc rejected the generated file:\n$output\n${numbered(protoText)}")
      }
      val files = FileDescriptorSet.parseFrom(Files.readAllBytes(dir.resolve("out.pb"))).getFileList.asScala
      val built = new java.util.HashMap[String, FileDescriptor]
      files.foreach { proto =>
        val dependencies = proto.getDependencyList.asScala.map(name => built.get(name)).toArray
        val file         =
          try FileDescriptor.buildFrom(proto, dependencies)
          catch {
            case e: DescriptorValidationException =>
              throw new AssertionError(
                s"protobuf-java rejected protoc's descriptor of the generated file: ${e.getMessage}\n${numbered(protoText)}"
              )
          }
        built.put(proto.getName, file)
      }
      built.get("generated.proto")
    } finally delete(dir)
  }

  /**
   * `text` with a line number before each line, as protoc's
   * `src/generated.proto:LINE:COL` counts them.
   */
  private[this] def numbered(text: String): String =
    text.linesIterator.zipWithIndex.map { case (line, idx) =>
      val number = f"${idx + 1}%4d |"
      if (line.isEmpty) number else s"$number $line"
    }.mkString("\n")

  private[this] def delete(dir: Path): Unit = {
    val paths = Files.walk(dir)
    try paths.sorted(Comparator.reverseOrder[Path]()).forEach(path => Files.deleteIfExists(path): Unit)
    finally paths.close()
  }
}
