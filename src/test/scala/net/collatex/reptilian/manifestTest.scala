package net.collatex.reptilian

import com.sun.net.httpserver.HttpServer
import org.scalatest.funsuite.AnyFunSuite
import os.Path

import java.net.{InetSocketAddress, URI}

import scala.util.Using
import net.collatex.reptilian.ManifestValidator.{validateJsonManifest, validatePostSchemaRules}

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

  // Utility to read JSON files from resources
  def readResource(path: String): String =
    val stream = getClass.getResourceAsStream(path)
    Option(stream).getOrElse(throw new RuntimeException(s"Could not load resource: $path"))
    scala.io.Source.fromInputStream(stream).mkString

  test("validateJsonManifest should accept a valid manifest") {
    val json = readResource("/manifests/validManifest.json")

    val result =
      Option(getClass.getResourceAsStream("/manifestSchema.json")) match {
        case None => fail("Schema resource not found")
        case Some(stream) =>
          Using.resource(stream) { is =>
            ManifestValidator.validateJsonManifest(json, is)
          }
      }

    assert(result == Right(true))
  }

  test("validateJsonManifest should reject a manifest missing required keys") {
    val json = readResource("/manifests/invalidManifest.json")

    val result =
      Option(getClass.getResourceAsStream("/manifestSchema.json")) match {
        case None => fail("Schema resource not found")
        case Some(stream) =>
          Using.resource(stream) { is =>
            ManifestValidator.validateJsonManifest(json, is)
          }
      }

    result match {
      case Left(error) => assert(error.contains("required property"))
      case Right(_)    => fail("Expected validation to fail but it succeeded.")
    }
  }
  test("valid JSON manifest with content witnesses should pass validation") {
    val manifest =
      """
        |{
        |  "witnesses": [
        |    { "id": "A", "content": "Lorem ipsum" },
        |    { "id": "B", "content": "Dolor sit amet" }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isRight)
  }

  test("valid JSON manifest with tokens and unknown fields should pass validation") {
    val manifest =
      """
        |{
        |  "witnesses": [
        |    {
        |      "id": "T1",
        |      "tokens": [
        |        { "t": "foo", "extra": true },
        |        { "t": "bar", "another": 5 }
        |      ]
        |    }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isRight)
  }

  test("valid JSON manifest with contentFilesystem should pass validation") {
    val manifest =
      """
        |{
        |  "witnesses": [
        |    {
        |      "id": "T1",
               "contentFilesystem": "witness-c.txt"
        |    }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isRight)
  }

  test("JSON manifest missing 'witnesses' key should fail validation") {
    val manifest =
      """
        |{
        |  "algorithm": "levenshtein"
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isLeft)
  }

  test("JSON manifest with witness having both 'content' and 'tokens' should fail validation") {
    val manifest =
      """
        |{
        |  "witnesses": [
        |    {
        |      "id": "X",
        |      "content": "abc",
        |      "tokens": [{ "t": "abc" }]
        |    }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isLeft)
  }

  test("JSON manifest with witness missing 'content', 'tokens', and contentFilesystem should fail validation") {
    val manifest =
      """
        |{
        |  "witnesses": [
        |    { "id": "Y" }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isLeft)
  }

  test("JSON manifest with token missing required 't' field should fail validation") {
    val manifest =
      """
        |{
        |  "witnesses": [
        |    {
        |      "id": "Z",
        |      "tokens": [{ "n": "missing-t" }]
        |    }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isLeft)
  }

  test("JSON manifest with token having wrong types should fail validation") {
    val manifest =
      """
        |{
        |  "witnesses": [
        |    {
        |      "id": "WrongTypes",
        |      "tokens": [
        |        { "t": 123, "n": false, "w": "oops", "g": null }
        |      ]
        |    }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isLeft)
  }

  test("JSON valid manifest with obsolete top-level options should pass validation") {
    val manifest =
      """
        |{
        |  "algorithm": "levenshtein",
        |  "tokenComparator": "caseInsensitive",
        |  "witnesses": [
        |    { "id": "W", "content": "Some text" }
        |  ]
        |}
      """.stripMargin
    val schemaStream = getClass.getResourceAsStream("/manifestSchema.json")
    val result = validateJsonManifest(manifest, schemaStream)
    assert(result.isRight)
  }

  test("post-schema JSON validation fails when some but not all witnesses have color") {
    val manifest =
      """
      {
        "witnesses": [
          { "id": "A", "content": "A text", "color": "#ff0000" },
          { "id": "B", "content": "B text" }
        ]
      }
    """
    val result = validatePostSchemaRules(manifest)
    assert(result.isLeft)
    result match
      case Left(errors) =>
        assert(errors.exists(_.contains("Either all witnesses must have 'color' or none may have it")))
      case Right(_) =>
        fail("Expected validation to fail, but it succeeded")
  }

  test("post-schema JSON validation fails when witness ids are not unique") {
    val manifest =
      """
      {
        "witnesses": [
          { "id": "dup", "content": "Text A" },
          { "id": "dup", "content": "Text B" }
        ]
      }
    """
    val result = validatePostSchemaRules(manifest)
    assert(result.isLeft)
    result match
      case Left(errors) =>
        assert(errors.exists(_.contains("Duplicate witness id(s)")))
      case Right(_) =>
        fail("Expected validation to fail, but it succeeded")
  }

  test("post-schema JSON validation succeeds when color is consistent and ids are unique") {
    val manifest =
      """
      {
        "witnesses": [
          { "id": "A", "content": "First", "color": "#ff0000" },
          { "id": "B", "content": "Second", "color": "#00ff00" }
        ]
      }
    """
    val result = validatePostSchemaRules(manifest)
    assert(result.isRight)
  }

  test("post-schema JSON validation succeeds when no witness has color") {
    val manifest =
      """
      {
        "witnesses": [
          { "id": "W1", "content": "X" },
          { "id": "W2", "content": "Y" }
        ]
      }
    """
    val result = validatePostSchemaRules(manifest)
    assert(result.isRight)
  }
