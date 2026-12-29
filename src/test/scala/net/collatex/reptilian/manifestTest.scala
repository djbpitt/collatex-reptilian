package net.collatex.reptilian

import com.sun.net.httpserver.HttpServer
import org.scalatest.funsuite.AnyFunSuite
import os.Path

import java.net.{InetSocketAddress, URI}
import scala.xml.XML

class manifestTest extends AnyFunSuite:
  /* Test ability to resolve JSON manifest location */
  test("resolveManifestString detects local relative JSON path") {
    val localPath = "src/test/resources/manifests/test-manifest.json"
    val expected = Right(
      ManifestData(ManifestSource.Local(Path(localPath, os.pwd)), ManifestFormat.Json)
    )
    val result = resolveManifestString(localPath)
    assert(result == expected)
  }
  test("resolveManifestString detects local absolute JSON path") {
    val localPath = os.pwd / "src" / "test" / "resources" / "manifests" / "test-manifest.json"
    val expected = Right(
      ManifestData(ManifestSource.Local(localPath), ManifestFormat.Json)
    )
    val result = resolveManifestString(localPath.toString)
    assert(result == expected)
  }

  /* Test ability to retrieve JSON manifest */
  test("retrieveManifestJson loads from local relative ManifestSource") {
    val manifestPath = Path("src/test/resources/manifests/test-manifest.json", os.pwd)
    val expected = Right(os.read(manifestPath))
    val result = retrieveManifestJson(ManifestSource.Local(manifestPath))
    assert(result == expected)
  }
  test("retrieveManifestJson loads from local absolute ManifestSource") {
    val manifestPath = os.pwd / "src" / "test" / "resources" / "manifests" / "test-manifest.json"
    val expected = Right(os.read(manifestPath))
    val result = retrieveManifestJson(ManifestSource.Local(manifestPath))
    assert(result == expected)
  }
  test("retrieveManifestJson loads from remote ManifestSource via ad-hoc http server") {
    val manifestPath = Path("src/test/resources/manifests/test-manifest.json", os.pwd)
    val expected = Right(os.read(manifestPath))

    val server = HttpServer.create(new InetSocketAddress(0), 0)
    server.createContext(
      "/manifest.json",
      exchange => {
        val bytes = os.read.bytes(manifestPath)
        exchange.sendResponseHeaders(200, bytes.length)
        val osStream = exchange.getResponseBody
        osStream.write(bytes)
        osStream.close()
      }
    )
    server.start()

    try {
      val port = server.getAddress.getPort
      val manifestUrl = URI.create(s"http://localhost:$port/manifest.json").toURL
      val result = retrieveManifestJson(ManifestSource.Remote(manifestUrl))
      assert(result == expected)
    } finally {
      server.stop(0)
    }
  }

  test("validateJson preserves complete JSON Schema error messages") {
    val manifestPath = os.temp(
      contents = "{}",
      suffix = ".json"
    )

    try {
      val result =
        ManifestValidator.validateJson(ManifestSource.Local(manifestPath))

      result match
        case Left(errors) =>
          assert(errors.startsWith("Manifest failed JSON Schema validation:\n"))
          assert(errors.contains("witnesses"))
        case Right(_) =>
          fail("Expected JSON Schema validation to fail")
    } finally os.remove(manifestPath)
  }

  test("validateJson preserves complete semantic error messages on separate lines") {
    val manifestPath = os.temp(
      contents = """{
          |  "witnesses": [
          |    {"id": "A", "content": "Hello", "color": "red"},
          |    {"id": "A", "content": "World"}
          |  ]
          |}""".stripMargin,
      suffix = ".json"
    )

    try {
      val result =
        ManifestValidator.validateJson(ManifestSource.Local(manifestPath))

      val expected = Left(
        """Manifest failed semantic validation:
          |Either all witnesses must have 'color' or none may have it.
          |Duplicate witness id(s): A""".stripMargin
      )

      assert(result == expected)
    } finally {
      os.remove(manifestPath)
    }
  }
