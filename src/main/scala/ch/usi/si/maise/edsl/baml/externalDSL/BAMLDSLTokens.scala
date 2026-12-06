package ch.usi.si.maise.edsl.baml.externalDSL

import org.parboiled2.*
import ch.usi.si.maise.edsl.baml.model.*
import ch.usi.si.maise.edsl.common.Token

/** A parser for tokens in the BAML language, with semantic actions.
  *
  * It defines keywords, symbols, identifiers, and literals. Differently from
  * the version of Assignment 02, the tokens that are relevant for the language
  * features are positioned, i.e., the rules produce a Token[T] that wraps the
  * solution model object together with its position in the script.
  */
trait BAMLTokens extends BAMLBase:

  /** A meta-rule that turns a rule without semantic actions into a rule that
    * produces a positioned token (see course slides). The token has the
    * matched string both as representation and as element.
    */
  def positioned(innerRule: () => Rule0): Rule1[Token[String]] = rule:
    push(cursor) ~ capture(innerRule()) ~> ((cursor: Int, rep: String) =>
      Token(Position(cursor, input), rep, rep)
    )

  /** Whitespace handling: every token can be optionally followed by whitespace.
    * In parboiled there is no explicit way to ignore some characters, so we
    * explicitly consume whitespace after each token.
    */
  def WS = rule:
    anyOf(" \t\n\r")

  /** Zero or more whitespaces.
    */
  def WSS = rule:
    zeroOrMore(WS).named("whitespace")

  /** A method to help construct keywords to be recognized. Each keyword is a
    * token in the language, so it is followed by whitespaces.
    *
    * A keyword cannot be immediately followed by a letter, digit, or
    * underscore: otherwise, `int` would match the beginning of `interval`.
    *
    * This version returns a positioned token.
    */
  def keyword(keywordRep: String): Rule1[Token[String]] = rule:
    positioned(() =>
      rule:
        keywordRep ~ !(LetterOrDigitOrUnderscore)
    ) ~ WSS

  /** A method to help construct symbols to be recognized. The purpose is the
    * same of the keyword method. This version returns a positioned token.
    */
  def symbol(symbolRep: String): Rule1[Token[String]] = rule:
    positioned(() =>
      rule:
        symbolRep
    ) ~ WSS

  /** This method is for keywords for which we do not care to retrieve them as
    * tokens.
    */
  def keyword0(keywordRep: String): Rule0 = rule:
    keywordRep ~ !(LetterOrDigitOrUnderscore) ~ WSS

  /** This method is for symbols for which we do not care to retrieve them as
    * tokens.
    */
  def symbol0(symbolRep: String): Rule0 = rule:
    symbolRep ~ WSS

  /** Keyword declarations. All the keywords produce a positioned token.
    */
  def `class` = keyword("class")
  def `enum` = keyword("enum")
  def `client` = keyword("client")
  def `function` = keyword("function")
  def `llm` = keyword("llm")
  def `provider` = keyword("provider")
  def `options` = keyword("options")
  def `env` = keyword("env")
  def `prompt` = keyword("prompt")
  def `@alias` = keyword("@alias")
  def `@description` = keyword("@description")

  /** The keywords of the primitive types produce a token with the
    * corresponding type.
    */
  def `bool`: Rule1[Token[BAMLPrimitiveType]] = rule:
    keyword("bool") ~> ((t: Token[String]) =>
      t.map(_ => BAMLPrimitiveType.BoolType)
    )
  def `int`: Rule1[Token[BAMLPrimitiveType]] = rule:
    keyword("int") ~> ((t: Token[String]) =>
      t.map(_ => BAMLPrimitiveType.IntType)
    )
  def `float`: Rule1[Token[BAMLPrimitiveType]] = rule:
    keyword("float") ~> ((t: Token[String]) =>
      t.map(_ => BAMLPrimitiveType.FloatType)
    )
  def `string`: Rule1[Token[BAMLPrimitiveType]] = rule:
    keyword("string") ~> ((t: Token[String]) =>
      t.map(_ => BAMLPrimitiveType.StringType)
    )
  def `null`: Rule1[Token[BAMLPrimitiveType]] = rule:
    keyword("null") ~> ((t: Token[String]) =>
      t.map(_ => BAMLPrimitiveType.NullType)
    )

  /** Any keyword of the language, without semantic actions. No keyword is the
    * prefix of another one, so the order is not relevant.
    */
  def Keyword: Rule0 = rule:
    ("class" | "enum" | "client" | "llm" | "provider" | "options" | "env" |
      "true" | "false" | "bool" | "int" | "float" | "string" | "null" |
      "function" | "prompt" | "@alias" | "@description") ~
      !(LetterOrDigitOrUnderscore)

  /** Symbols. All the symbols produce a positioned token, except the comma:
    * it is only used as a separator in lists, where a rule without value is
    * needed.
    */
  def `{` = symbol("{")
  def `}` = symbol("}")
  def `(` = symbol("(")
  def `)` = symbol(")")
  def `<` = symbol("<")
  def `>` = symbol(">")
  def `.` = symbol(".")
  def `:` = symbol(":")
  def `->` = symbol("->")
  def `,` = symbol0(",")

  /** Type suffixes. These cannot be declared with backticks: parboiled2
    * interprets a rule named `?` as its own optional operator. They produce a
    * positioned token, so that the type can be constructed from it.
    */
  def OptionalTypeSuffix: Rule1[Token[String]] = symbol("?")
  def ListTypeSuffix: Rule1[Token[String]] = symbol("[]")

  def Letter = rule:
    "a" - "z" | "A" - "Z"

  def Digit = rule:
    "0" - "9"

  def Underscore = rule:
    "_"

  def LetterOrDigitOrUnderscore = rule:
    (Letter | Digit | Underscore).named("letter, digit, or underscore")

  /** Keywords cannot be used as identifiers.
    */
  def InvalidIdentifier = rule:
    Keyword

  def Identifier0 = () =>
    rule:
      !(InvalidIdentifier) ~
        (Letter | Underscore) ~ zeroOrMore(LetterOrDigitOrUnderscore)

  /** A rule to parse identifiers, producing a positioned Name.
    */
  def Identifier: Rule1[Token[Name]] = rule:
    positioned(Identifier0) ~ WSS ~> ((stringToken: Token[String]) =>
      stringToken.map(Name.apply)
    )

  // Literals

  def StringLiteral0 = () =>
    rule:
      "\"" ~ zeroOrMore(noneOf("\"\n")) ~ "\""

  /** A string literal: any character except double quotes and newlines. The
    * representation of the token includes the quotes, the value does not.
    */
  def StringLiteralRule: Rule1[Token[BAMLStringValue]] = rule:
    positioned(StringLiteral0) ~ WSS ~> ((stringToken: Token[String]) =>
      stringToken.map: stringWithQuotes =>
        BAMLStringValue(stringWithQuotes.drop(1).dropRight(1))
    )

  /** The digits of an integer number, without sign.
    */
  def IntegerDigits = rule:
    ("0") | (("1" - "9") ~ zeroOrMore(Digit))

  def IntLiteral0 = () =>
    rule:
      optional("-") ~ IntegerDigits

  def IntLiteralRule: Rule1[Token[BAMLIntValue]] = rule:
    positioned(IntLiteral0) ~ WSS ~> ((stringToken: Token[String]) =>
      stringToken.map(intRep => BAMLIntValue(intRep.toInt))
    )

  def FloatLiteral0 = () =>
    rule:
      optional("-") ~ IntegerDigits ~ "." ~ oneOrMore(Digit)

  def FloatLiteralRule: Rule1[Token[BAMLFloatValue]] = rule:
    positioned(FloatLiteral0) ~ WSS ~> ((stringToken: Token[String]) =>
      stringToken.map(floatRep => BAMLFloatValue(floatRep.toDouble))
    )

  def BoolLiteral0 = () =>
    rule:
      ("true" | "false") ~ !(LetterOrDigitOrUnderscore)

  def BoolLiteralRule: Rule1[Token[BAMLBoolValue]] = rule:
    positioned(BoolLiteral0) ~ WSS ~> ((stringToken: Token[String]) =>
      stringToken.map(boolRep => BAMLBoolValue(boolRep == "true"))
    )

  def BlockString0 = () =>
    rule:
      "#\"" ~ zeroOrMore(!("\"#") ~ ANY) ~ "\"#"

  /** A block string, used for prompts: any text (including newlines and double
    * quotes) between `#"` and `"#`. This token usually spans more than one
    * line. The representation of the token includes the delimiters, the value
    * does not.
    */
  def BlockStringRule: Rule1[Token[BAMLPrompt]] = rule:
    positioned(BlockString0) ~ WSS ~> ((stringToken: Token[String]) =>
      stringToken.map: stringWithDelimiters =>
        BAMLPrompt(stringWithDelimiters.drop(2).dropRight(2))
    )

  /** A reference to an environment variable, e.g. `env.OPENAI_API_KEY`. The
    * token is the one of the name of the variable.
    */
  def EnvVariableRule: Rule1[Token[BAMLEnvVariable]] = rule:
    `env` ~ `.` ~ Identifier ~> ((_, _, nameToken: Token[Name]) =>
      nameToken.map(name => BAMLEnvVariable(name))
    )

  /** Provider names. Some names are prefixes of others (e.g., `openai` and
    * `openai-generic`), so longer names must be tried first.
    */
  def ProviderName: Rule0 = rule:
    ("openai-responses" | "openai-generic" | "openai" | "azure-openai" |
      "anthropic" | "google-ai" | "vertex-ai" | "aws-bedrock") ~
      !(LetterOrDigitOrUnderscore | "-")

  def BareProvider0 = () =>
    rule:
      ProviderName

  def QuotedProvider0 = () =>
    rule:
      "\"" ~ ProviderName ~ "\""

  /** A provider, either bare (`anthropic`) or quoted (`"anthropic"`). The
    * representation of the token includes the quotes, if any.
    */
  def ProviderRule: Rule1[Token[BAMLProvider]] = rule:
    (positioned(BareProvider0) | positioned(QuotedProvider0)) ~ WSS ~> (
      (stringToken: Token[String]) =>
        stringToken.map: providerRep =>
          val providerName = providerRep.replace("\"", "")
          BAMLProvider.values
            .find(provider => provider.rep == providerName)
            .get
    )

end BAMLTokens
