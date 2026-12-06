package ch.usi.si.maise.edsl.baml.externalDSL

import org.scalatest.*
import matchers.*
import scala.util.Success

import org.scalatest.wordspec.AnyWordSpec

import ch.usi.si.maise.edsl.baml.model.*
import ch.usi.si.maise.edsl.common.Token

/** This suite tests the parser combinators for tokens in the BAML language.
  * The tests check both the element of the tokens and their position. The test
  * descriptions obtained by running the tests should be more than enough.
  */
class TokenTests extends AnyWordSpec with should.Matchers with TestUtils:

  /** Checks that the token starts at the beginning of the parsed string, and
    * that its representation is the string without the trailing spaces.
    */
  def checkTokenAtStart[T](token: Token[T], stringToParse: String) =
    token.rep should equal(stringToParse.strip())
    token.pos.line should equal(1)
    token.pos.column should equal(1)
    token.vscPos.line.toInt should equal(0)
    token.vscPos.character.toInt should equal(0)

  def keywordTest(keyword: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(keyword)
    val result = parser.Keyword.run()
    checkResultAndCursor(keyword, result, parser, testSuccessful)

  def positionedKeywordTest(keyword: String, stringToParse: String) =
    val parser = BAMLParser(stringToParse)
    val result = parser.keyword(keyword).run()
    checkResultAndCursor(stringToParse, result, parser, true)
    inside(result):
      case Success(token) =>
        token.elem should equal(keyword)
        checkTokenAtStart(token, stringToParse)

  def positionedSymbolTest(symbol: String, stringToParse: String) =
    val parser = BAMLParser(stringToParse)
    val result = parser.symbol(symbol).run()
    checkResultAndCursor(stringToParse, result, parser, true)
    inside(result):
      case Success(token) =>
        token.elem should equal(symbol)
        checkTokenAtStart(token, stringToParse)

  def identifierTest(identifier: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(identifier)
    val result = parser.Identifier.run()
    checkResultAndCursor(identifier, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem should equal(Name(identifier.strip()))
          checkTokenAtStart(token, identifier)
    end if

  def providerTest(provider: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(provider)
    val result = parser.ProviderRule.run()
    checkResultAndCursor(provider, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem.rep should equal(
            provider.strip().stripPrefix("\"").stripSuffix("\"")
          )
          checkTokenAtStart(token, provider)
    end if

  def stringLiteralTest(literal: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(literal)
    val result = parser.StringLiteralRule.run()
    checkResultAndCursor(literal, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem should equal(
            BAMLStringValue(
              literal.strip().substring(1, literal.strip().size - 1)
            )
          )
          checkTokenAtStart(token, literal)
    end if

  def intLiteralTest(literal: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(literal)
    val result = parser.IntLiteralRule.run()
    checkResultAndCursor(literal, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem should equal(BAMLIntValue(literal.strip().toInt))
          checkTokenAtStart(token, literal)
    end if

  def floatLiteralTest(literal: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(literal)
    val result = parser.FloatLiteralRule.run()
    checkResultAndCursor(literal, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem should equal(BAMLFloatValue(literal.strip().toDouble))
          checkTokenAtStart(token, literal)
    end if

  def boolLiteralTest(literal: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(literal)
    val result = parser.BoolLiteralRule.run()
    checkResultAndCursor(literal, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem should equal(BAMLBoolValue(literal.strip() == "true"))
          checkTokenAtStart(token, literal)
    end if

  def envVariableTest(envVariable: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(envVariable)
    val result = parser.EnvVariableRule.run()
    checkResultAndCursor(envVariable, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem should equal(
            BAMLEnvVariable(Name(envVariable.strip().stripPrefix("env.")))
          )
    end if

  def blockStringTest(literal: String, testSuccessful: Boolean = true) =
    val parser = BAMLParser(literal)
    val result = parser.BlockStringRule.run()
    checkResultAndCursor(literal, result, parser, testSuccessful)
    if (testSuccessful) then
      inside(result):
        case Success(token) =>
          token.elem should equal(
            BAMLPrompt(literal.strip().stripPrefix("#\"").stripSuffix("\"#"))
          )
          checkTokenAtStart(token, literal)
    end if

  val possibleSpaces = List("", "  ", "\n", " \n  ", "\t\n \t\r\n ")

  val keywords = List(
    "class", "enum", "client", "llm", "provider", "options", "env", "true",
    "false", "bool", "int", "float", "string", "null", "function", "prompt",
    "@alias", "@description"
  )
  val positionedKeywords = List(
    "class", "enum", "client", "function", "llm", "provider", "options",
    "env", "prompt", "@alias", "@description"
  )
  val positionedSymbols = List("{", "}", "(", ")", "<", ">", ".", ":", "->")
  val keywordPrefixes = List("classes", "integer", "nullable", "prompts")
  val possibleIdentifiers = List("foo", "Resume", "_test", "api_key", "map")
  val invalidIdentifiers = List("1foo", "class", "foo-bar")

  val providers = List(
    "openai", "openai-responses", "openai-generic", "azure-openai",
    "anthropic", "google-ai", "vertex-ai", "aws-bedrock"
  )
  val invalidProviders =
    List("openai2", "OpenAI", "open-ai", "\"openai", "mistral")

  val possibleStrings = List("\"\"", "\"gpt-4o, e.g. claude-sonnet-4.5!\"")
  val possibleIntLiterals = List("0", "-42", "999123")
  val invalidIntLiterals = List("01", "A", "-", "_1")
  val possibleFloatLiterals = List("0.7", "-12.25")
  val invalidFloatLiterals = List("1.", ".5", "01.2", "1,5")
  val possibleBoolLiterals = List("true", "false")
  val invalidEnvVariables = List("env.", "ENV.X", "env.1X", "env.class")
  val possibleBlockStrings = List(
    "#\"\"#",
    "#\"Extract the resume from: {{ resume }}\"#",
    "#\"\n  Say \"hello\" to {{ name }}.\n  {{ ctx.output_format }}\n\"#"
  )
  val invalidBlockStrings =
    List("#\"unterminated", "\"plain\"", "# \"spaced\"#", "#\"wrong end\" #")

  "The BAML parser" when:
    "parsing keywords" should:
      keywords.foreach: (keyword) =>
        s"recognize the `${keyword}` keyword" in:
          keywordTest(keyword)
      "not recognize a keyword as the prefix of a longer word" in:
        keywordPrefixes.foreach: word =>
          keywordTest(word, testSuccessful = false)
      positionedKeywords.foreach: (keyword) =>
        s"produce a positioned token for the `${keyword}` keyword with space variants" in:
          possibleSpaces.foreach: spaceType =>
            positionedKeywordTest(keyword, s"${keyword}${spaceType}")

    "parsing symbols" should:
      positionedSymbols.foreach: (symbol) =>
        s"produce a positioned token for the `${symbol}` symbol with space variants" in:
          possibleSpaces.foreach: spaceType =>
            positionedSymbolTest(symbol, s"${symbol}${spaceType}")

    "parsing identifiers" should:
      possibleIdentifiers.foreach: (identifier) =>
        s"recognize `${identifier}` as a possible identifier and produce a positioned Name(\"${identifier}\")" in:
          possibleSpaces.foreach: spaceType =>
            identifierTest(s"${identifier}${spaceType}")
      invalidIdentifiers.foreach: (identifier) =>
        s"not recognize `${identifier}` as an valid identifier" in:
          identifierTest(s"$identifier", testSuccessful = false)

    "parsing providers" should:
      providers.foreach: (provider) =>
        s"recognize `${provider}`, bare or quoted, and produce the corresponding positioned BAMLProvider" in:
          possibleSpaces.foreach: spaceType =>
            providerTest(s"${provider}${spaceType}")
            providerTest(s"\"${provider}\"${spaceType}")
      "not recognize invalid providers" in:
        invalidProviders.foreach: provider =>
          providerTest(provider, testSuccessful = false)

    "parsing string literals" should:
      possibleStrings.foreach: (stringLiteral) =>
        s"recognize ${stringLiteral} as a string literal and produce a positioned BAMLStringValue" in:
          possibleSpaces.foreach: spaceType =>
            stringLiteralTest(s"${stringLiteral}${spaceType}")
      "not recognize a string literal without an ending quoting mark" in:
        stringLiteralTest("\" an invalid string", testSuccessful = false)
      "not recognize a string literal spanning multiple lines" in:
        stringLiteralTest("\"an invalid\nstring\"", testSuccessful = false)

    "parsing int literals" should:
      possibleIntLiterals.foreach: (intLiteral) =>
        s"recognize ${intLiteral} as an int literal and produce a positioned BAMLIntValue" in:
          possibleSpaces.foreach: spaceType =>
            intLiteralTest(s"${intLiteral}${spaceType}")
      "not recognize invalid int literals" in:
        invalidIntLiterals.foreach: intLiteral =>
          intLiteralTest(intLiteral, testSuccessful = false)

    "parsing float literals" should:
      possibleFloatLiterals.foreach: (floatLiteral) =>
        s"recognize ${floatLiteral} as a float literal and produce a positioned BAMLFloatValue" in:
          possibleSpaces.foreach: spaceType =>
            floatLiteralTest(s"${floatLiteral}${spaceType}")
      "not recognize invalid float literals" in:
        invalidFloatLiterals.foreach: floatLiteral =>
          floatLiteralTest(floatLiteral, testSuccessful = false)

    "parsing bool literals" should:
      possibleBoolLiterals.foreach: (boolLiteral) =>
        s"recognize ${boolLiteral} as a bool literal and produce a positioned BAMLBoolValue" in:
          possibleSpaces.foreach: spaceType =>
            boolLiteralTest(s"${boolLiteral}${spaceType}")

    "parsing environment variables" should:
      "recognize `env.OPENAI_API_KEY` as an environment variable and produce a BAMLEnvVariable positioned on its name" in:
        possibleSpaces.foreach: spaceType =>
          envVariableTest(s"env.OPENAI_API_KEY${spaceType}")
        val result = BAMLParser("env.OPENAI_API_KEY").EnvVariableRule.run()
        inside(result):
          case Success(token) =>
            token.rep should equal("OPENAI_API_KEY")
            token.pos.column should equal(5)
      "not recognize invalid environment variables" in:
        invalidEnvVariables.foreach: envVariable =>
          envVariableTest(envVariable, testSuccessful = false)

    "parsing block strings" should:
      possibleBlockStrings.foreach: (blockString) =>
        s"recognize `${blockString.replace("\n", "\\n")}` as a block string and produce a positioned BAMLPrompt" in:
          possibleSpaces.foreach: spaceType =>
            blockStringTest(s"${blockString}${spaceType}")
      "not recognize invalid block strings" in:
        invalidBlockStrings.foreach: blockString =>
          blockStringTest(blockString, testSuccessful = false)

    "computing the range of a token" should:
      "end a token on a single line right after its last character" in:
        val result = BAMLParser("Resume  ").Identifier.run()
        inside(result):
          case Success(token) =>
            token.vscRange.start.line.toInt should equal(0)
            token.vscRange.start.character.toInt should equal(0)
            token.vscRange.end.line.toInt should equal(0)
            token.vscRange.end.character.toInt should equal(6)
      "end a token spanning more lines on its last line" in:
        val result = BAMLParser("#\"first\n  second\n  \"#\n").BlockStringRule.run()
        inside(result):
          case Success(token) =>
            token.vscRange.start.line.toInt should equal(0)
            token.vscRange.start.character.toInt should equal(0)
            token.vscRange.end.line.toInt should equal(2)
            token.vscRange.end.character.toInt should equal(4)

end TokenTests

/** Add further tests in this class.
  */
class AdditionalTokenTests extends AnyWordSpec with should.Matchers with TestUtils:

end AdditionalTokenTests
