import java.io.File
import java.nio.charset.StandardCharsets

import sbt.io.IO
import sbt.io.syntax.*

/** RuntimeVersionsGen generates the Scala source of the versions of the runtimes that the tests run from the files
  * pinning them.
  */
object RuntimeVersionsGen:

  /** The files pinning the versions relative to the repository root, with the names of the tools to read from them. */
  private val tools: Seq[(String, Seq[String])] = Seq(
    "mise.toml" -> Seq("node", "python", "ruby", "java", "dotnet", "perl", "http:icu4c", "http:boost-config"),
    ".config/mise/conf.d/php.toml" -> Seq("http:php", "http:pcre2"),
    "requirements.txt" -> Seq("regex")
  )

  /** The pattern of a pinned version, which is `name = "version"` or a table of mise, or `name==version` of pip. */
  private val pin = """(?m)^(?:(\w+) = "(.+)"|\[tools\."(.+)"\]\nversion = "(.+)"|(\w+)==(.+))$""".r

  def generate(root: File, dir: File): File =
    val entries = tools.flatMap: (path, names) =>
      val pins = pin
        .findAllMatchIn(IO.read(root / path, StandardCharsets.UTF_8))
        .map(_.subgroups.filter(_ != null))
        .collect { case List(name, version) => name -> version }
        .toMap
      names.map: name =>
        val version = pins.getOrElse(name, sys.error(s"`$path` does not pin the version of `$name`"))
        s"""    "$name" -> ("$version", "$path")"""
    val source =
      s"""|// This file is generated from ${tools.map((path, _) => s"`$path`").mkString(", ")}
          |// by `project/RuntimeVersionsGen.scala`. Do not edit it.
          |package codes.quine.labs.recheck
          |
          |/** RuntimeVersions has the versions of the runtimes that the tests run. */
          |object RuntimeVersions:
          |
          |  /** The pinned versions by the names of the tools, with the files pinning them. */
          |  val values: Map[String, (String, String)] = Map(
          |${entries.mkString(",\n")}
          |  )
          |""".stripMargin
    val file = dir / "codes" / "quine" / "labs" / "recheck" / "RuntimeVersions.scala"
    if !file.exists() || IO.read(file, StandardCharsets.UTF_8) != source then
      IO.write(file, source, StandardCharsets.UTF_8)
    file
