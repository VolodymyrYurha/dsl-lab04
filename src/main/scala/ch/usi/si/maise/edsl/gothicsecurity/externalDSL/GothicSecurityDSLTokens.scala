package ch.usi.si.maise.edsl.gothicsecurity.externalDSL

import org.parboiled2.*
import ch.usi.si.maise.edsl.common.Token
import ch.usi.si.maise.edsl.gothicsecurity.model.Name
import ch.usi.si.maise.edsl.gothicsecurity.model.Code

/** A parser for tokens in the gothic security language.
  *
  * It defines keywords, symbols, identifiers, and literals.
  *
  * The only semantic actions provided are for identifiers (producing Name
  * objects) and for code literals (producing Code objects.)
  */
trait GothicSecurityDSLTokens extends Parser:

  def positioned(innerRule: () => Rule0): Rule1[Token[String]] = rule:
    push(cursor) ~ capture(innerRule()) ~> ((cursor: Int, rep: String) => Token(Position(cursor, input), rep, rep))
  

  /** Whitespace handling: every token can be optionally followed by whitespace.
    * In parboiled there is no explicit way to ignore some characters, so we .
    */
  def WS = rule:
    anyOf(" \t\n\r")

  /** Zero or more whitespaces.
    */
  def WSS = rule:
    zeroOrMore(WS).named("whitespace")

  /** A method to help construct keywords to be recognized. Each keyword is a
    * token in the language, so it is followed by whitespaces. We use this
    * method to declare keywords in order to avoid repeating "~ WSS" for each
    * keyword declaration.
    */
  def keyword(keywordRep: String): Rule1[Token[String]] = rule:
    positioned(() => 
      rule:
        keywordRep
    ) ~ WSS

    /** A method to help construct symbols to be recognized. The purpose is the
      * same of the keyword method.
      */
  def symbol(symbolRep: String): Rule1[Token[String]] = rule:
    positioned(() => 
      rule:
        symbolRep
    ) ~ WSS

  def symbol0(symbolRep: String): Rule0 = rule:
    symbolRep ~ WSS
  /** Keyword declarations We declare keywords using a convention in parboiled,
    * i.e. by using backticks. This helps distinguishing methods that express
    * rules in the DSL from other identifiers. In particular we use the
    * backticks for keywords, operators, and punctuation.
    *
    * This allows also to declare rules that have the same name of scala
    * keywords, that in principle could not be used for as method names.
    */
  def `statemachine` = keyword("statemachine")
  def `state` = keyword("state")
  def `with` = keyword("with")
  def `states` = keyword("states")
  def `actions` = keyword("actions")
  def `commands` = keyword("commands")
  def `code` = keyword("code")
  def `events` = keyword("events")
  def `transitions` = keyword("transitions")
  def `from` = keyword("from")
  def `assert` = keyword("assert")
  def `equals` = keyword("equals")

  /** We let the `reset` keyword return an object (singleton) to track its
    * presence in the semantic rules of events declarations.
    */
  def `reset`: Rule1[Token[RESET.type]] = rule:
    keyword("reset") ~> ((stringToken) => stringToken.map(_ => RESET))

  /** We let the `initial` keyword return an object (singleton) to track its
    * presence in the semantic rules of state declarations.
    */
  def `initial`: Rule1[Token[INITIAL.type]] = rule:
    keyword("initial") ~> ((stringToken) => stringToken.map(_ => INITIAL))

  def AnyKeyword = rule:
    `statemachine` | `with` | `states` | `state` | `actions` | `initial` | `commands` | `code` | `events` |
      `transitions` | `from` | `reset`

  def `{` = rule:
    symbol("{")
  def `}` = rule:
    symbol("}")
  def `;` = rule:
    symbol(";")
  def `,` = rule:
    symbol0(",")
  def `->` = rule:
    symbol("->")
  def `)` = rule:
    symbol(")")
  def `(` = rule:
    symbol("(")

  def Letter = rule:
    "a" - "z" | "A" - "Z"

  def Digit = rule:
    "0" - "9"

  def Underscore = rule:
    "_"

  def LetterOrDigitOrUnderscore = rule:
    (Letter | Digit | Underscore).named("letter, digit, or underscore")

  def InvalidIdentifier = rule:
    AnyKeyword ~ !(LetterOrDigitOrUnderscore)

  val Identifier0 = () => rule:
    !(InvalidIdentifier) ~ 
      Letter ~ zeroOrMore(LetterOrDigitOrUnderscore)

  def Identifier: Rule1[Token[Name]] = rule:
    positioned(Identifier0) ~ WSS ~> ((stringToken: Token[String]) => stringToken.map(Name.apply) )

  def UppercaseLetter = rule:
    "A" - "Z"

  val Code0 = () => rule:
    "'" ~ 4.times(UppercaseLetter) ~ "'"

  def CodeLiteral = rule:
    positioned(Code0) ~ WSS ~> ((stringToken: Token[String]) => stringToken.map(rep => Code(rep.drop(1).dropRight(1))))

end GothicSecurityDSLTokens