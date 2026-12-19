package net.collatex.reptilian.display

import DisplayFunctions.*
import DisplayTestFixtures.*
import org.scalatest.funsuite.AnyFunSuite
import ox.Chunk
import ox.flow.Flow

class SerializationTerminationTest extends AnyFunSuite:

  private def assertTerminalLf(result: Either[String, Flow[Chunk[Byte]]]): Unit =
    result match
      case Left(error) => fail(s"Serialization failed: $error")
      case Right(flow) =>
        val bytes = flow.runToList().flatten.toArray
        assert(bytes.nonEmpty, "Serialized output is empty")
        assert(bytes.last == 0x0a.toByte, "Serialized output does not end with LF")
        assert(!bytes.endsWith(Array(0x0d.toByte, 0x0a.toByte)), "Serialized output ends with CRLF")
        assert(!bytes.endsWith(Array(0x0a.toByte, 0x0a.toByte)), "Serialized output ends with two consecutive LFs")
        ()

  OutputFormat.values.foreach { format =>
    test(s"${format.canonicalName} serialization ends with a single LF") {
      assertTerminalLf(
        displayDispatch(
          alignment,
          gTa,
          sigla,
          List("pink", "aqua"),
          List.fill(sigla.size)(None),
          format
        )
      )
    }
  }

  test("Alternative horizontal-table flow ends with a single LF") {
    assertTerminalLf(emitTableHorizontalFlow(alignment, sigla, gTa))
  }
