package net.collatex.reptilian

import java.io.{ByteArrayOutputStream, PrintStream}
import java.nio.charset.StandardCharsets.UTF_8
import org.scalatest.funsuite.AnyFunSuite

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
