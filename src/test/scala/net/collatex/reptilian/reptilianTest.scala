package net.collatex.reptilian
import org.scalatest.*

import scala.util.Using
import net.collatex.reptilian.ManifestValidator.{
  validateJsonManifest,
  validatePostSchemaRules
}
import org.scalatest.funsuite.AnyFunSuite

class reptilianTest extends AnyFunSuite:
  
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
  test("valid manifest with content witnesses should pass validation") {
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

  test("valid manifest with tokens and unknown fields should pass validation") {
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

  test("manifest missing 'witnesses' key should fail validation") {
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

  test("manifest with witness having both 'content' and 'tokens' should fail validation") {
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

  test("manifest with witness missing both 'content' and 'tokens' should fail validation") {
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

  test("manifest with token missing required 't' field should fail validation") {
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

  test("manifest with token having wrong types should fail validation") {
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

  test("valid manifest with top-level options should pass validation") {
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

  test("post-schema validation fails when some but not all witnesses have color") {
    val manifest = """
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

  test("post-schema validation fails when witness ids are not unique") {
    val manifest = """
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

  test("post-schema validation succeeds when color is consistent and ids are unique") {
    val manifest = """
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

  test("post-schema validation succeeds when no witness has color") {
    val manifest = """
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
