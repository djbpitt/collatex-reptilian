package net.collatex.reptilian

import org.scalatest.funsuite.AnyFunSuite
import java.nio.file.{Files, Path}
import java.nio.file.attribute.PosixFilePermissions
import scala.jdk.CollectionConverters.*
import ParseArgs.{CliOptions, HtmlExtension, PipelineExit}
import net.collatex.reptilian.display.OutputFormat

class ParseArgsContractTest extends AnyFunSuite:

  private val manifest = "manifest.json"

  private val supportedFormats = Vector(
    "ribbon" -> OutputFormat.Ribbon,
    "table" -> OutputFormat.TableH,
    "table-h" -> OutputFormat.TableH,
    "table-v" -> OutputFormat.TableV,
    "html-h" -> OutputFormat.HtmlH,
    "html-v" -> OutputFormat.HtmlV,
    "json" -> OutputFormat.Json,
    "dot" -> OutputFormat.Dot,
    "svg" -> OutputFormat.Svg,
    "svg-rich" -> OutputFormat.SvgRich,
    "graphml" -> OutputFormat.GraphMl,
    "tei" -> OutputFormat.Tei,
    "xml" -> OutputFormat.Xml
  )

  private def assertSuccess(
      args: Seq[String],
      expectedManifest: String = manifest,
      formats: Set[OutputFormat] = Set(OutputFormat.TableH),
      htmlExtension: HtmlExtension = HtmlExtension.Html,
      output: Option[String] = None
  ) =
    val expected = CliOptions(expectedManifest, formats, htmlExtension, output)

    assert(ParseArgs.parseArgs(args) == Right(expected))

  private def assertFailure(args: Seq[String]) =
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
      formats = Set(OutputFormat.Svg)
    )

  test("An explicit HTML extension does not affect the format default"):
    assertSuccess(
      Seq(manifest, "-e", "xhtml"),
      htmlExtension = HtmlExtension.Xhtml
    )

  test("Supplying an output path does not affect defaults"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      assertSuccess(
        Seq(manifest, "-o", output),
        output = Some(output)
      )
      ()
    }

  // Supported formats and canonical names

  for (input, canonical) <- supportedFormats do
    test(s"Format '$input' resolves to '${canonical.canonicalName}'"):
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
          formats = Set(OutputFormat.HtmlH),
          htmlExtension = HtmlExtension.Xhtml,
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
          formats = Set(OutputFormat.HtmlH),
          htmlExtension = HtmlExtension.Xhtml,
          output = Some(output)
        )
    }

  // Multiple formats and normalization

  test("Multiple distinct formats are accepted with an output path"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString
      assertSuccess(
        Seq(manifest, "-f", "table", "svg", "tei", "-o", output),
        formats = Set(OutputFormat.TableH, OutputFormat.Svg, OutputFormat.Tei),
        output = Some(output)
      )
      ()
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
        formats = Set(OutputFormat.TableH, OutputFormat.Svg),
        output = Some(output)
      )
      ()
    }

  test("Format ordering does not affect the parsed options"):
    withTempDirectory { directory =>
      val output = directory.resolve("collation").toString

      for values <- Vector("table", "svg", "tei").permutations do
        assertSuccess(
          Seq(manifest, "-f") ++ values ++ Seq("-o", output),
          formats = Set(OutputFormat.TableH, OutputFormat.Svg, OutputFormat.Tei),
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
      ()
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
      ()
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
      ()
    }

  for (spelling, extension) <- Seq("html" -> HtmlExtension.Html, "xhtml" -> HtmlExtension.Xhtml) do
    test(s"HTML extension '$spelling' is accepted"):
      assertSuccess(
        Seq(manifest, "-e", spelling),
        htmlExtension = extension
      )

  for extension <- Seq("htm", ".html", "XHTML") do
    test(s"Unsupported HTML extension '$extension' is rejected"):
      assertFailure(Seq(manifest, "-e", extension))

  test("HTML extension may be specified for non-HTML output"):
    assertSuccess(
      Seq(manifest, "-f", "svg", "-e", "xhtml"),
      formats = Set(OutputFormat.Svg),
      htmlExtension = HtmlExtension.Xhtml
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
      ()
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
      ()
    }

  test("An output filename containing spaces is accepted"):
    withTempDirectory { directory =>
      val output = directory.resolve("my collation").toString
      assertSuccess(
        Seq(manifest, "-o", output),
        output = Some(output)
      )
      ()
    }

  test("A nonexistent output parent directory is rejected"):
    withTempDirectory { directory =>
      val output = directory.resolve("missing").resolve("collation")
      assertFailure(Seq(manifest, "-o", output.toString))
      assert(!Files.exists(output.getParent))
      ()
    }

  test("A regular file cannot serve as the output parent directory"):
    withTempDirectory { directory =>
      val file = Files.createFile(directory.resolve("regular-file"))
      val output = file.resolve("collation")
      assertFailure(Seq(manifest, "-o", output.toString))
      ()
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
        ()
      finally {
        Files.setPosixFilePermissions(readOnly, originalPermissions)
        ()
      }
    }

  test("A filesystem root is not a valid output base path"):
    withTempDirectory { directory =>
      val root = directory.toAbsolutePath.getRoot.toString
      assertFailure(Seq(manifest, "-o", root))
      ()
    }

  test("A filename consisting entirely of periods is rejected"):
    withTempDirectory { directory =>
      val output = directory.resolve("...").toString
      assertFailure(Seq(manifest, "-o", output))
      ()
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
      ()
    }

  // ============================================================
  // Help handling
  // ============================================================

  /** Require a successful help request and return its help text. */
  private def assertHelp(args: Seq[String]): String =
    ParseArgs.parseArgs(args) match
      case Left(PipelineExit.Help(text)) =>
        assert(text.trim.nonEmpty, "Help text must not be empty")
        text

      case Left(PipelineExit.Error(message)) =>
        fail(s"Expected help, but received an error: $message")

      case Right(result) =>
        fail(s"Expected help, but parsing returned: $result")

  // ------------------------------------------------------------
  // Help recognition and precedence
  // ------------------------------------------------------------

  private val helpInvocations = Vector(
    Seq("--help"),
    Seq("-h"),
    Seq(manifest, "--help"),
    Seq("--help", manifest),
    Seq("manifest.txt", "--help"),
    Seq("--unknown", "--help"),
    Seq("--help", "--unknown"),
    Seq(manifest, "-f", "--help"),
    Seq(manifest, "-e", "invalid", "--help"),
    Seq(manifest, "-f", "table", "svg", "--help")
  )

  for args <- helpInvocations do
    test(s"Help request takes precedence: ${args.mkString(" ")}"):
      val _ = assertHelp(args)

  // ------------------------------------------------------------
  // Help content and consistency
  // ------------------------------------------------------------

  test("Short and long help options produce identical help text"):
    assert(assertHelp(Seq("-h")) == assertHelp(Seq("--help")))

  test("Help text is independent of other command-line arguments"):
    val expected = assertHelp(Seq("--help"))

    for args <- helpInvocations do
      assert(
        assertHelp(args) == expected,
        s"Help text differs for: ${args.mkString(" ")}"
      )

  test("Help documents all current named options and their aliases"):
    val help = assertHelp(Seq("--help"))

    for option <- Seq(
        "-f",
        "--format",
        "-e",
        "--html-extension",
        "-o",
        "--output",
        "-h",
        "--help"
      )
    do
      assert(
        help.contains(option),
        s"Help does not document $option"
      )

  test("Help documents the required JSON manifest"):
    val help = assertHelp(Seq("--help"))

    assert(help.contains("manifest-filename"))
    assert(help.contains(".json"))

  test("Help documents all supported output formats"):
    val help = assertHelp(Seq("--help"))

    for (spelling, _) <- supportedFormats do
      assert(
        help.linesIterator.exists { line =>
          line.trim.split("\\s+", 2).headOption.contains(spelling)
        },
        s"Help does not document format '$spelling'"
      )

  test("Help documents the default output format and HTML extension"):
    val help = assertHelp(Seq("--help"))
    val normalized = help.replaceAll("\\s+", " ")

    assert(
      normalized.contains(
        "table Plain-text table, horizontal (one row per witness) (default)"
      ),
      "Help does not identify table as the default format"
    )

    assert(
      normalized.contains("html (default) or xhtml"),
      "Help does not identify html as the default HTML extension"
    )

  test("Help documents the output requirement for multiple formats"):
    val help = assertHelp(Seq("--help"))
    val normalized = help.replaceAll("\\s+", " ")

    assert(
      normalized.contains(
        "Multiple distinct output formats require an --output value"
      ),
      "Help does not explain the output requirement for multiple formats"
    )

  test("Help does not advertise obsolete options or output formats"):
    val help = assertHelp(Seq("--help"))

    for obsolete <- Seq(
        "--debug",
        "table-html-h",
        "table-html-v",
        "flow:"
      )
    do
      assert(
        !help.contains(obsolete),
        s"Help advertises obsolete item '$obsolete'"
      )

    // Match the obsolete --html option as a complete name,
    // without matching the current --html-extension option.
    assert(
      """--html(?![\w-])""".r.findFirstIn(help).isEmpty,
      "Help advertises obsolete --html option"
    )

    assert(
      """(?<![\w-])-d(?![\w-])""".r.findFirstIn(help).isEmpty,
      "Help advertises obsolete -d option"
    )

  // ------------------------------------------------------------
  // Error diagnostics and generated usage
  // ------------------------------------------------------------

  private def assertErrorWithHelp(args: Seq[String]) =
    val expectedHelp = assertHelp(Seq("--help")).trim

    ParseArgs.parseArgs(args) match
      case Left(PipelineExit.Error(message)) =>
        val normalized = message.trim

        assert(
          normalized.endsWith(expectedHelp),
          "Error message does not end with the generated help text"
        )

        val diagnostic =
          normalized.dropRight(expectedHelp.length).trim

        assert(
          diagnostic.nonEmpty,
          "Error message contains help but no error diagnostic"
        )

      case Left(PipelineExit.Help(_)) =>
        fail("Expected an error diagnostic, but received help")

      case Right(result) =>
        fail(s"Expected a parsing error, but received: $result")

  test("Unknown option produces a diagnostic and generated help"):
    assertErrorWithHelp(
      Seq(manifest, "--unknown")
    )

  test("Application-specific validation produces a diagnostic and generated help"):
    assertErrorWithHelp(
      Seq(manifest, "-f", "table", "svg")
    )

  private def assertDiagnostic(
                                args: Seq[String],
                                expectedDiagnostic: String
                              ): Unit =
    ParseArgs.parseArgs(args) match
      case Left(PipelineExit.Error(message)) =>
        val diagnostic = message.linesIterator.next()
        assert(
          diagnostic.contains(expectedDiagnostic),
          s"Unexpected diagnostic: $diagnostic"
        )
        ()

      case Left(PipelineExit.Help(_)) =>
        fail("Expected a parsing error, but received help")

      case Right(result) =>
        fail(s"Expected parsing failure, got: $result")

  test("Unrecognized format is reported as an invalid format value"):
    assertDiagnostic(
      Seq(manifest, "-f", "nonsense"),
      "Invalid format values: nonsense"
    )

  test("Unrecognized format after a valid format is reported correctly"):
    assertDiagnostic(
      Seq(manifest, "-f", "table", "nonsense"),
      "Invalid format values: nonsense"
    )

  test("Unrecognized format before a valid format is reported correctly"):
    assertDiagnostic(
      Seq(manifest, "-f", "nonsense", "table"),
      "Invalid format values: nonsense"
    )

  test("Unrecognized format before the manifest is reported correctly"):
    assertDiagnostic(
      Seq("-f", "nonsense", manifest),
      "Invalid format values: nonsense"
    )

  test("Empty format option is reported as requiring a value"):
    assertDiagnostic(
      Seq(manifest, "-f"),
      "--format requires at least one value"
    )

  test("Excess positional argument is reported as excess"):
    assertDiagnostic(
      Seq(manifest, "nonsense"),
      "Excess arguments"
    )