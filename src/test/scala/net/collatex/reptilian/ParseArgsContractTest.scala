package net.collatex.reptilian

import org.scalatest.funsuite.AnyFunSuite
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import scala.jdk.CollectionConverters.*
import ParseArgs.PipelineExit

class ParseArgsContractTest extends AnyFunSuite:

  private val manifest = "manifest.json"

  private val supportedFormats = Vector(
    "ribbon" -> "ribbon",
    "table" -> "table-h",
    "table-h" -> "table-h",
    "table-v" -> "table-v",
    "html-h" -> "html-h",
    "html-v" -> "html-v",
    "json" -> "json",
    "svg" -> "svg",
    "svg-rich" -> "svg-rich",
    "graphml" -> "graphml",
    "tei" -> "tei",
    "xml" -> "xml"
  )

  private def assertSuccess(
      args: Seq[String],
      expectedManifest: String = manifest,
      formats: Set[String] = Set("table-h"),
      htmlExtension: String = "html",
      output: Option[String] = None
  ): Unit =
    val expectedMap =
      Map(
        "--format" -> formats,
        "--html-extension" -> Set(htmlExtension)
      ) ++ output.map(path => "--output" -> Set(path))

    assert(
      ParseArgs.parseArgs(args) ==
        Right((expectedManifest, expectedMap))
    )

  private def assertFailure(args: Seq[String]): Unit =
    ParseArgs.parseArgs(args) match
      case Left(PipelineExit.Error(message)) =>
        assert(message.trim.nonEmpty)

      case Left(PipelineExit.Help(_)) =>
        fail("Expected a parsing error, but received help")

      case Right(result) =>
        fail(s"Expected parsing failure, got: $result")

  private def withTempDirectory(testBody: Path => Unit): Unit =
    val directory = Files.createTempDirectory("parse-args-test-")
    try testBody(directory)
    finally
      val paths = Files.walk(directory)
      try
        paths.iterator().asScala.toVector.reverse.foreach { path =>
          Files.deleteIfExists(path)
        }
      finally paths.close()

  // Defaults

  test("Omitted options receive their effective defaults"):
    assertSuccess(Seq(manifest))

  test("Explicit defaults are equivalent to omitted options"):
    assertSuccess(Seq(manifest, "-f", "table", "-e", "html"))

  test("Omitted format and both horizontal table spellings are equivalent"):
    val defaultResult = ParseArgs.parseArgs(Seq(manifest))
    val tableResult = ParseArgs.parseArgs(Seq(manifest, "-f", "table"))
    val tableHResult = ParseArgs.parseArgs(Seq(manifest, "-f", "table-h"))

    assert(defaultResult.isRight)
    assert(defaultResult == tableResult)
    assert(defaultResult == tableHResult)

  test("An explicit format does not affect the HTML extension default"):
    assertSuccess(
      Seq(manifest, "-f", "svg"),
      formats = Set("svg")
    )

  test("An explicit HTML extension does not affect the format default"):
    assertSuccess(
      Seq(manifest, "-e", "xhtml"),
      htmlExtension = "xhtml"
    )

  test("Supplying an output path does not affect defaults"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      assertSuccess(
        Seq(manifest, "-o", output),
        output = Some(output)
      )
    }

  // Supported formats and canonical names

  for (input, canonical) <- supportedFormats do
    test(s"Format '$input' resolves to '$canonical'"):
      assertSuccess(
        Seq(manifest, "-f", input),
        formats = Set(canonical)
      )

  // Aliases and option ordering

  test("Long and short option names are interchangeable"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString

      for
        formatSwitch <- Seq("-f", "--format")
        extensionSwitch <- Seq("-e", "--html-extension")
        outputSwitch <- Seq("-o", "--output")
      do
        assertSuccess(
          Seq(
            manifest,
            formatSwitch,
            "html-h",
            extensionSwitch,
            "xhtml",
            outputSwitch,
            output
          ),
          formats = Set("html-h"),
          htmlExtension = "xhtml",
          output = Some(output)
        )
    }

  test("Named option ordering does not affect the result"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      val options = Vector(
        Seq("-f", "html-h"),
        Seq("-e", "xhtml"),
        Seq("-o", output)
      )

      for permutation <- options.permutations do
        assertSuccess(
          Seq(manifest) ++ permutation.flatten,
          formats = Set("html-h"),
          htmlExtension = "xhtml",
          output = Some(output)
        )
    }

  // Multiple formats and normalization

  test("Multiple distinct formats are accepted with an output path"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      assertSuccess(
        Seq(manifest, "-f", "table", "svg", "tei", "-o", output),
        formats = Set("table-h", "svg", "tei"),
        output = Some(output)
      )
    }

  test("Repeated identical format values are deduplicated"):
    assertSuccess(
      Seq(manifest, "-f", "table", "table")
    )

  test("Synonymous format values are normalized and deduplicated"):
    for values <- Seq(
        Seq("table", "table-h"),
        Seq("table-h", "table"),
        Seq("table-h", "table-h")
      )
    do assertSuccess(Seq(manifest, "-f") ++ values)

  test("Multiple distinct formats require an output path"):
    for values <- Seq(
        Seq("table", "svg"),
        Seq("table", "svg", "table"),
        Seq("table", "table-h", "svg")
      )
    do assertFailure(Seq(manifest, "-f") ++ values)

  test("Normalization precedes distinct-format counting"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      assertSuccess(
        Seq(
          manifest,
          "-f",
          "table",
          "table-h",
          "svg",
          "-o",
          output
        ),
        formats = Set("table-h", "svg"),
        output = Some(output)
      )
    }

  test("Format ordering does not affect the compatibility map"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString

      for values <- Vector("table", "svg", "tei").permutations do
        assertSuccess(
          Seq(manifest, "-f") ++ values ++ Seq("-o", output),
          formats = Set("table-h", "svg", "tei"),
          output = Some(output)
        )
    }

  // Manifest argument

  test("A manifest argument is required"):
    assertFailure(Seq.empty)
    assertFailure(Seq("-f", "svg"))

  for invalidManifest <- Seq(
      "manifest.xml",
      "manifest.txt",
      "manifest",
      "manifest.JSON"
    )
  do
    test(s"Invalid manifest filename '$invalidManifest' is rejected"):
      assertFailure(Seq(invalidManifest))

  test("Manifest validation is independent of the output path"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString

      for invalidManifest <- Seq(
          "manifest.xml",
          "manifest.txt",
          "manifest"
        )
      do assertFailure(Seq(invalidManifest, "-o", output))
    }

  test("Additional unassociated positional arguments are rejected"):
    assertFailure(Seq(manifest, "another.json"))

  for validManifest <- Seq(
      "data/manifest.json",
      "https://example.org/manifest.json"
    )
  do
    test(s"Manifest resource '$validManifest' is accepted"):
      assertSuccess(
        Seq(validManifest),
        expectedManifest = validManifest
      )

  // Missing option values

  for option <- Seq(
      "-f",
      "--format",
      "-e",
      "--html-extension",
      "-o",
      "--output"
    )
  do
    test(s"Explicitly empty option '$option' is rejected"):
      assertFailure(Seq(manifest, option))

  test("An empty option before another option is rejected"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString

      assertFailure(Seq(manifest, "-f", "-o", output))
      assertFailure(Seq(manifest, "-e", "-f", "svg"))
      assertFailure(Seq(manifest, "-o", "-f", "svg"))
    }

  // Excess scalar values

  test("The HTML extension option accepts exactly one value"):
    assertFailure(Seq(manifest, "-e", "html", "xhtml"))
    assertFailure(Seq(manifest, "-e", "html", "html"))

  test("The output option accepts exactly one value"):
    withTempDirectory { directory =>
      val first = directory.resolve("first").toString
      val second = directory.resolve("second").toString

      assertFailure(Seq(manifest, "-o", first, second))
      assertFailure(Seq(manifest, "-o", first, first))
    }

  // Duplicate switches

  test("Repeated format switches are rejected"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString

      for
        first <- Seq("-f", "--format")
        second <- Seq("-f", "--format")
      do
        assertFailure(
          Seq(
            manifest,
            first,
            "table",
            second,
            "svg",
            "-o",
            output
          )
        )
        assertFailure(
          Seq(manifest, first, "table", second, "table")
        )
    }

  test("A repeated format switch without values is rejected"):
    assertFailure(Seq(manifest, "-f", "table", "-f"))

  test("Repeated HTML extension switches are rejected"):
    for
      first <- Seq("-e", "--html-extension")
      second <- Seq("-e", "--html-extension")
      secondValue <- Seq("html", "xhtml")
    do
      assertFailure(
        Seq(manifest, first, "html", second, secondValue)
      )

  test("Repeated output switches are rejected"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString

      for
        first <- Seq("-o", "--output")
        second <- Seq("-o", "--output")
      do
        assertFailure(
          Seq(manifest, first, output, second, output)
        )
    }

  // Controlled vocabularies

  for invalidFormat <- Seq(
      "nonexistent",
      "table-html-h",
      "table-html-v",
      "flow",
      "SVG"
    )
  do
    test(s"Unsupported format '$invalidFormat' is rejected"):
      assertFailure(Seq(manifest, "-f", invalidFormat))

  test("Every supplied format must be valid"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      assertFailure(
        Seq(manifest, "-f", "table", "nonexistent", "-o", output)
      )
    }

  for extension <- Seq("html", "xhtml") do
    test(s"HTML extension '$extension' is accepted"):
      assertSuccess(
        Seq(manifest, "-e", extension),
        htmlExtension = extension
      )

  for extension <- Seq("htm", ".html", "XHTML") do
    test(s"Unsupported HTML extension '$extension' is rejected"):
      assertFailure(Seq(manifest, "-e", extension))

  test("HTML extension may be specified for non-HTML output"):
    assertSuccess(
      Seq(manifest, "-f", "svg", "-e", "xhtml"),
      formats = Set("svg"),
      htmlExtension = "xhtml"
    )

  // Unknown and obsolete switches

  for args <- Seq(
      Seq("--unknown", "value"),
      Seq("-z", "value"),
      Seq("--debug"),
      Seq("-d"),
      Seq("--html", "xhtml"),
      Seq("unexpected-value"),
      Seq("-f", "svg", "--unknown", "value")
    )
  do
    test(s"Unsupported arguments '${args.mkString(" ")}' are rejected"):
      assertFailure(Seq(manifest) ++ args)

  // Filesystem validation

  test("A simple relative output filename is accepted"):
    assertSuccess(
      Seq(manifest, "-o", "collation"),
      output = Some("collation")
    )

  test("An output filename in a writable directory is accepted"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      assertSuccess(
        Seq(manifest, "-o", output),
        output = Some(output)
      )
      assert(!Files.exists(Path.of(output)))
    }

  test("An output filename in a nested directory is accepted"):
    withTempDirectory { directory =>
      val nested = Files.createDirectories(
        directory.resolve("results").resolve("nested")
      )
      val output = nested.resolve("collation").toString

      assertSuccess(
        Seq(manifest, "-o", output),
        output = Some(output)
      )
    }

  test("An output filename containing spaces is accepted"):
    withTempDirectory { directory =>
      val output = directory.resolve("my collation").toString
      assertSuccess(
        Seq(manifest, "-o", output),
        output = Some(output)
      )
    }

  test("A nonexistent output parent directory is rejected"):
    withTempDirectory { directory =>
      val output = directory.resolve("missing").resolve("collation")
      assertFailure(Seq(manifest, "-o", output.toString))
      assert(!Files.exists(output.getParent))
    }

  test("A regular file cannot serve as the output parent directory"):
    withTempDirectory { directory =>
      val file = Files.createFile(directory.resolve("regular-file"))
      val output = file.resolve("collation")
      assertFailure(Seq(manifest, "-o", output.toString))
    }

  test("A non-writable output parent directory is rejected"):
    withTempDirectory { directory =>
      val readOnly = Files.createDirectory(directory.resolve("readonly"))

      assume(
        Files
          .getFileStore(readOnly)
          .supportsFileAttributeView("posix"),
        "POSIX permissions are unavailable"
      )

      val originalPermissions = Files.getPosixFilePermissions(readOnly)

      try
        Files.setPosixFilePermissions(
          readOnly,
          PosixFilePermissions.fromString("r-x------")
        )

        assume(
          !Files.isWritable(readOnly),
          "Cannot establish a non-writable directory"
        )

        val output = readOnly.resolve("collation").toString
        assertFailure(Seq(manifest, "-o", output))
      finally Files.setPosixFilePermissions(readOnly, originalPermissions)
    }

  test("A filesystem root is not a valid output base path"):
    withTempDirectory { directory =>
      val root = directory.toAbsolutePath.getRoot.toString
      assertFailure(Seq(manifest, "-o", root))
    }

  test("A filename consisting entirely of periods is rejected"):
    withTempDirectory { directory =>
      val output = directory.resolve("...").toString
      assertFailure(Seq(manifest, "-o", output))
    }

  test("An invalid filesystem path produces a parsing failure"):
    assertFailure(Seq(manifest, "-o", "invalid\u0000path"))

  test("The original output path string is preserved"):
    withTempDirectory { directory =>
      val output = directory.resolve(".").resolve("collation").toString
      assertSuccess(
        Seq(manifest, "-o", output),
        output = Some(output)
      )
    }
