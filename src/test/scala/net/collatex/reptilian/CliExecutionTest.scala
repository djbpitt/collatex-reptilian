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
        |C | dummy content  | C""".stripMargin

    assert(result.exitCode == 0)
    assert(result.stdout == expected)
    assert(result.stderr.isEmpty)
