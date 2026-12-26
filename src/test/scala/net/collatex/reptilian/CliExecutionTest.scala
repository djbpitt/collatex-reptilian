package net.collatex.reptilian

import java.io.{ByteArrayOutputStream, IOException, OutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.Assertion

class CliExecutionTest extends AnyFunSuite:

  private case class CliResult(
      exitCode: Int,
      stdout: String,
      stderr: String
  )

  private def execute(args: String*): CliResult =
    val stdoutBuffer = new ByteArrayOutputStream()
    val stderrBuffer = new ByteArrayOutputStream()
    val stdout = new PrintStream(stdoutBuffer, true, UTF_8)
    val stderr = new PrintStream(stderrBuffer, true, UTF_8)

    try
      val exitCode = runCli(args, stdout, stderr)
      stdout.flush()
      stderr.flush()
      CliResult(
        exitCode,
        stdoutBuffer.toString(UTF_8),
        stderrBuffer.toString(UTF_8)
      )
    finally
      stdout.close()
      stderr.close()

  /** Helper: Run a test in an isolated temporary directory. */
  private def withTempDirectory(testBody: os.Path => Assertion): Assertion =
    val directory = os.temp.dir()
    try testBody(directory)
    finally os.remove.all(directory)

  /** Helper: Verify successful and silent filesystem delivery. */
  private def assertSilentSuccess(result: CliResult): Assertion =
    assert(result.exitCode == 0)
    assert(result.stdout.isEmpty)
    assert(result.stderr.isEmpty)

  private val manifestPath =
    "src/test/resources/manifests/test-manifest.json"

  test("Help returns exit code 0 and writes help to stdout only"):
    val result = execute("--help")

    assert(result.exitCode == 0)
    assert(result.stdout.startsWith("Usage:"))
    assert(result.stdout.contains("Manifest:"))
    assert(result.stdout.contains("Options:"))
    assert(result.stdout.contains("Allowed formats:"))
    assert(result.stderr.isEmpty)

  test("Unknown option returns exit code 1 and writes diagnostic and help to stderr only"):
    val result = execute(manifestPath, "--unknown")
    val help = execute("--help").stdout

    assert(result.exitCode == 1)
    assert(result.stdout.isEmpty)
    assert(result.stderr.startsWith("Error: Unknown option"))
    assert(result.stderr.contains("unknown"))
    assert(result.stderr.endsWith(help))

  test("Multiple distinct formats without output return exit code 1"):
    val result = execute(manifestPath, "-f", "table", "svg")
    val help = execute("--help").stdout

    assert(result.exitCode == 1)
    assert(result.stdout.isEmpty)
    assert(
      result.stderr.startsWith(
        "Error: Multiple distinct output formats require an --output value"
      )
    )
    assert(result.stderr.endsWith(help))

  test("Help takes precedence over invalid arguments"):
    val result = execute(manifestPath, "--unknown", "--help")
    val help = execute("--help").stdout

    assert(result.exitCode == 0)
    assert(result.stdout == help)
    assert(result.stderr.isEmpty)

  test("Successful default collation returns exit code 0 and writes alignment to stdout only"):
    val result = execute(manifestPath)
    val expected =
      """A | dummy content  | A
        |B | dummy content  | B
        |C | dummy content  | C""".stripMargin + "\n"

    assert(result.exitCode == 0)
    assert(result.stdout == expected)
    assert(result.stderr.isEmpty)

  test("Explicit dot format produces DOT graph output"):
    val result = execute(manifestPath, "-f", "dot")

    assert(result.exitCode == 0)
    assert(result.stderr.isEmpty)

    val lines = result.stdout.linesIterator.map(_.trim).toVector

    assert(lines.head == "digraph G {")
    assert(lines.last == "}")

    val expectedStatements = Set(
      """-1.0 [label="[Start]"]""",
      """0.0 [label="dummy content"]""",
      """1.0 [label="a"]""",
      """1.1 [label="b"]""",
      """1.2 [label="c"]""",
      """2147483647 [label="[End]"]""",
      """-1.0 -> 0.0 [label="A, B, C"]""",
      """0.0 -> 1.0 [label="A"]""",
      """0.0 -> 1.1 [label="B"]""",
      """0.0 -> 1.2 [label="C"]""",
      """1.0 -> 2147483647 [label="A"]""",
      """1.1 -> 2147483647 [label="B"]""",
      """1.2 -> 2147483647 [label="C"]"""
    )

    val actualStatements =
      lines.drop(1).dropRight(1).map(_.stripSuffix(";"))

    assert(actualStatements.size == expectedStatements.size)
    assert(actualStatements.toSet == expectedStatements)

  /* Integration tests */
  /* 1. Single-format delivery and output equivalence */
  test("Default format with output creates a horizontal-table file"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"
      val destination = directory / "collation.table-h.txt"

      val result = execute(
        manifestPath,
        "-o",
        basePath.toString
      )

      assertSilentSuccess(result)
      assert(os.isFile(destination))

      val expected =
        """A | dummy content  | A
          |B | dummy content  | B
          |C | dummy content  | C""".stripMargin + "\n"

      assert(os.read(destination) == expected)
    }

  test("Explicit JSON format creates a JSON file"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"
      val destination = directory / "collation.json"

      val result = execute(
        manifestPath,
        "-f",
        "json",
        "-o",
        basePath.toString
      )

      assertSilentSuccess(result)
      assert(os.isFile(destination))
      assert(Files.size(destination.toNIO) > 0)
    }

  test("Filesystem output is byte-for-byte identical to stdout output"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"
      val destination = directory / "collation.table-h.txt"

      val stdoutResult = execute(manifestPath)

      assert(stdoutResult.exitCode == 0)
      assert(stdoutResult.stderr.isEmpty)

      val fileResult = execute(
        manifestPath,
        "-o",
        basePath.toString
      )

      assertSilentSuccess(fileResult)

      val actual = Files.readAllBytes(destination.toNIO)
      val expected = stdoutResult.stdout.getBytes(UTF_8)

      assert(util.Arrays.equals(actual, expected))
    }

  /* 2. Multiple formats and alias deduplication */
  test("Multiple distinct formats create all expected files"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"

      val result = execute(
        manifestPath,
        "-f",
        "table",
        "json",
        "xml",
        "-o",
        basePath.toString
      )

      assertSilentSuccess(result)

      val expectedFilenames = Set(
        "collation.table-h.txt",
        "collation.json",
        "collation.xml"
      )

      val actualFilenames =
        os.list(directory).map(_.last).toSet

      assert(actualFilenames == expectedFilenames)

      expectedFilenames.foreach { filename =>
        assert(os.isFile(directory / filename))
        assert(Files.size((directory / filename).toNIO) > 0)
      }

      assert(actualFilenames.size == 3)
    }

  test("Table aliases produce only one output file"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"

      val result = execute(
        manifestPath,
        "-f",
        "table",
        "table-h",
        "-o",
        basePath.toString
      )

      assertSilentSuccess(result)

      val actualFilenames =
        os.list(directory).map(_.last).toSet

      assert(actualFilenames == Set("collation.table-h.txt"))
    }

  /* 3. HTML filename extensions */
  test("HTML output uses the html extension by default"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"

      val result = execute(
        manifestPath,
        "-f",
        "html-h",
        "-o",
        basePath.toString
      )

      assertSilentSuccess(result)

      val actualFilenames =
        os.list(directory).map(_.last).toSet

      assert(actualFilenames == Set("collation.table-h.html"))
    }

  test("Explicit XHTML extension produces an xhtml file"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"

      val result = execute(
        manifestPath,
        "-f",
        "html-h",
        "-e",
        "xhtml",
        "-o",
        basePath.toString
      )

      assertSilentSuccess(result)

      val actualFilenames =
        os.list(directory).map(_.last).toSet

      assert(actualFilenames == Set("collation.table-h.xhtml"))
    }

  /* 4. Overwrite existing output */
  test("CLI filesystem delivery overwrites an existing output file"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"
      val destination = directory / "collation.table-h.txt"

      os.write(destination, "Obsolete content\n" * 100)

      val result = execute(
        manifestPath,
        "-o",
        basePath.toString
      )

      assertSilentSuccess(result)

      val expected =
        """A | dummy content  | A
          |B | dummy content  | B
          |C | dummy content  | C""".stripMargin + "\n"

      assert(os.read(destination) == expected)
    }

  /* 5. Filesystem delivery failure */
  test("Filesystem delivery failure returns exit code 1"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"
      val destination = directory / "collation.json"

      os.makeDir(destination)

      val result = execute(
        manifestPath,
        "-f",
        "json",
        "-o",
        basePath.toString
      )

      assert(result.exitCode == 1)
      assert(result.stdout.isEmpty)
      assert(result.stderr.contains("Error [json]:"))
      assert(result.stderr.contains(destination.toString))
      assert(os.isDir(destination))
    }

  /* 6. Continue processing after failure */
  test("Multiple-format delivery continues after an individual failure"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"
      val jsonDestination = directory / "collation.json"
      val tableDestination = directory / "collation.table-h.txt"

      os.makeDir(jsonDestination)

      val result = execute(
        manifestPath,
        "-f",
        "json",
        "table",
        "-o",
        basePath.toString
      )

      assert(result.exitCode == 1)
      assert(result.stdout.isEmpty)
      assert(result.stderr.contains("Error [json]:"))
      assert(result.stderr.contains(jsonDestination.toString))
      assert(!result.stderr.contains("Error [table-h]:"))

      assert(os.isDir(jsonDestination))
      assert(os.isFile(tableDestination))

      val expected =
        """A | dummy content  | A
          |B | dummy content  | B
          |C | dummy content  | C""".stripMargin + "\n"

      assert(os.read(tableDestination) == expected)
    }

  /* 7. stdout delivery failure*/
  test("Stdout delivery failure returns exit code 1"):
    val failingStream = new OutputStream:
      override def write(value: Int): Unit =
        throw new IOException("Simulated stdout writing failure")

    val stderrBuffer = new ByteArrayOutputStream()
    val stdout = new PrintStream(failingStream, false, UTF_8)
    val stderr = new PrintStream(stderrBuffer, true, UTF_8)

    try
      val exitCode =
        runCli(Seq(manifestPath), stdout, stderr)

      stderr.flush()

      val diagnostic = stderrBuffer.toString(UTF_8)

      assert(exitCode == 1)
      assert(diagnostic.contains("Error [table-h]:"))
      assert(diagnostic.contains("stdout"))
      assert(diagnostic.contains("output stream reported an error"))
    finally
      stdout.close()
      stderr.close()

  /* 8. help does not create output */
  test("Help with output option does not create output files"):
    withTempDirectory { directory =>
      val basePath = directory / "collation"

      val result = execute(
        manifestPath,
        "-o",
        basePath.toString,
        "--help"
      )

      assert(result.exitCode == 0)
      assert(result.stdout.startsWith("Usage:"))
      assert(result.stderr.isEmpty)
      assert(os.list(directory).isEmpty)
    }
