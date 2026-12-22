package net.collatex.reptilian

import net.collatex.reptilian.OutputDelivery.outputFilename
import net.collatex.reptilian.ParseArgs.HtmlExtension
import net.collatex.reptilian.display.OutputFormat
import org.scalatest.funsuite.AnyFunSuite
import net.collatex.reptilian.OutputDelivery.writeToFile
import org.scalatest.Assertion

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import ox.Chunk
import ox.flow.Flow

class OutputDeliveryTest extends AnyFunSuite:

  private val basePath = "collation"

  // Expected filenames for each format with each HTML extension.
  private val expectedFilenames = Vector(
    (OutputFormat.Ribbon, "collation.ribbon.html", "collation.ribbon.xhtml"),
    (OutputFormat.TableH, "collation.table-h.txt", "collation.table-h.txt"),
    (OutputFormat.TableV, "collation.table-v.txt", "collation.table-v.txt"),
    (OutputFormat.HtmlH, "collation.table-h.html", "collation.table-h.xhtml"),
    (OutputFormat.HtmlV, "collation.table-v.html", "collation.table-v.xhtml"),
    (OutputFormat.Json, "collation.json", "collation.json"),
    (OutputFormat.Dot, "collation.dot", "collation.dot"),
    (OutputFormat.Svg, "collation.svg", "collation.svg"),
    (OutputFormat.SvgRich, "collation.rich.svg", "collation.rich.svg"),
    (OutputFormat.GraphMl, "collation.graphml", "collation.graphml"),
    (OutputFormat.Tei, "collation.tei.xml", "collation.tei.xml"),
    (OutputFormat.Xml, "collation.xml", "collation.xml")
  )

  /* Helper methods */

  /** 1. Run a test in an isolated temporary directory. */
  private def withTempDirectory(testBody: os.Path => Assertion): Assertion =
    val directory = os.temp.dir()
    try testBody(directory)
    finally os.remove.all(directory)

  /** 2. Construct a byte flow from one or more strings. */
  private def byteFlow(parts: String*): Flow[Chunk[Byte]] =
    Flow
      .fromIterator(parts.iterator)
      .map(part => Chunk.fromArray(part.getBytes(UTF_8)))

  /** 3. Read the actual bytes of a filesystem output. */
  private def readBytes(path: os.Path): Array[Byte] =
    Files.readAllBytes(path.toNIO)

  for (format, expectedHtml, expectedXhtml) <- expectedFilenames do

    test(s"${format.canonicalName} filename with HTML extension"):
      assert(
        outputFilename(basePath, format, HtmlExtension.Html) ==
          expectedHtml
      )

    test(s"${format.canonicalName} filename with XHTML extension"):
      assert(
        outputFilename(basePath, format, HtmlExtension.Xhtml) ==
          expectedXhtml
      )

  test("Relative base path with parent directory is preserved"):
    assert(
      outputFilename(
        "results/collation",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == "results/collation.json"
    )

  test("Absolute base path is preserved"):
    assert(
      outputFilename(
        "/tmp/collation",
        OutputFormat.SvgRich,
        HtmlExtension.Html
      ) == "/tmp/collation.rich.svg"
    )

  test("Existing output extension is not removed"):
    assert(
      outputFilename(
        "collation.json",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == "collation.json.json"
    )

  test("Existing unrelated extension is not removed"):
    assert(
      outputFilename(
        "collation.v2",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == "collation.v2.json"
    )

  test("Hidden filename is preserved"):
    assert(
      outputFilename(
        ".collation",
        OutputFormat.Json,
        HtmlExtension.Html
      ) == ".collation.json"
    )

  test("Spaces in base path are preserved"):
    assert(
      outputFilename(
        "my results/my collation",
        OutputFormat.Ribbon,
        HtmlExtension.Xhtml
      ) == "my results/my collation.ribbon.xhtml"
    )

  /* Base delivery and byte integrity */
  test("Successful delivery returns Right and creates a file"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"

      assert(!os.exists(destination))

      val result =
        writeToFile(destination.toString, byteFlow("content"))

      assert(result == Right(()))
      assert(os.isFile(destination))
    }

  test("Single-chunk content is preserved exactly"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"
      val expected = "Single chunk of content"

      val result =
        writeToFile(destination.toString, byteFlow(expected))

      assert(result == Right(()))
      assert(readBytes(destination).sameElements(expected.getBytes(UTF_8)))
    }

  test("Multiple chunks are written in order"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"
      val expected = "First second third"

      val result = writeToFile(
        destination.toString,
        byteFlow("First", " second", " third")
      )

      assert(result == Right(()))
      assert(readBytes(destination).sameElements(expected.getBytes(UTF_8)))
    }

  test("Non-ASCII UTF-8 content is preserved byte-for-byte"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"
      val expected = "café — Ελληνικά — кириллица — 中文"

      val result =
        writeToFile(destination.toString, byteFlow(expected))

      assert(result == Right(()))
      assert(readBytes(destination).sameElements(expected.getBytes(UTF_8)))
    }

  /* Terminal newline integrity */
  test("Delivery preserves content with terminal LF"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"
      val expected = "First line\nSecond line\n"

      val result =
        writeToFile(destination.toString, byteFlow(expected))

      assert(result == Right(()))
      assert(readBytes(destination).sameElements(expected.getBytes(UTF_8)))
    }

  test("Delivery preserves content without terminal LF"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"
      val expected = "First line\nSecond line"

      val result =
        writeToFile(destination.toString, byteFlow(expected))

      assert(result == Right(()))
      assert(readBytes(destination).sameElements(expected.getBytes(UTF_8)))
    }

  /* Overwriting and empty flow */
  test("Existing file is overwritten and truncated"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"

      os.write(destination, "Longer original file content")

      val expected = "Short"

      val result =
        writeToFile(destination.toString, byteFlow(expected))

      assert(result == Right(()))
      assert(readBytes(destination).sameElements(expected.getBytes(UTF_8)))
    }

  test("Empty flow produces an empty file"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"

      val result =
        writeToFile(destination.toString, byteFlow())

      assert(result == Right(()))
      assert(os.isFile(destination))
      assert(readBytes(destination).isEmpty)
    }

  /* Filesystem failures */
  test("Missing parent directory produces Left without creating directories"):
    withTempDirectory { directory =>
      val missingParent = directory / "missing"
      val destination = missingParent / "output.txt"

      val result =
        writeToFile(destination.toString, byteFlow("content"))

      assert(result.isLeft)
      assert(!os.exists(missingParent))
      assert(!os.exists(destination))
    }

  test("Destination that is a directory produces Left"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"
      os.makeDir(destination)

      val result =
        writeToFile(destination.toString, byteFlow("content"))

      assert(result.isLeft)
      assert(os.isDir(destination))
    }

  test("Filesystem failure diagnostic identifies the destination"):
    withTempDirectory { directory =>
      val destination = directory / "missing" / "output.txt"

      val result =
        writeToFile(destination.toString, byteFlow("content"))

      result match
        case Left(message) =>
          assert(message.contains(destination.toString))
        case Right(_) =>
          fail("Expected filesystem delivery to fail")
    }

  /* Failure during flow consumption: flow constructed successfully, but error
   *  occurs after it begins producing output */
  test("Exception during flow consumption produces Left"):
    withTempDirectory { directory =>
      val destination = directory / "output.txt"

      val content: Flow[Chunk[Byte]] =
        Flow.fromValues("First chunk", "Second chunk").map { part =>
          if part == "Second chunk" then throw new IllegalStateException("Simulated serialization failure")
          else Chunk.fromArray(part.getBytes(UTF_8))
        }

      val result =
        writeToFile(destination.toString, content)

      result match
        case Left(message) =>
          assert(message.contains(destination.toString))
          assert(message.contains("Simulated serialization failure"))
        case Right(_) =>
          fail("Expected flow consumption to fail")
    }
