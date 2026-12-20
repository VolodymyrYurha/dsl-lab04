package ch.usi.si.maise.edsl.baml.externalDSL

import org.parboiled2.*
import ch.usi.si.maise.edsl.baml.model.*
import ch.usi.si.maise.edsl.common.Token
import ch.usi.si.maise.edsl.baml.language.BAMLDeclarationBlockSymbol
import scala.util.Try

import facades.vscode.mod.SymbolKind
import facades.vscode.mod.{Range => VRange}

/** Trait to declare grammar rules for the BAML DSL. It extends the trait that
  * declares tokens, so that the corresponding methods are available and can be
  * used. This version has full semantic actions, leveraging a symbol table.
  *
  * Redeclarations (of names, and of members in a class or enum) are managed
  * via diagnostics. All the other errors fail the parser.
  */
trait BAMLRules extends BAMLTokens:

  /** A symbol table to support semantic model reconstruction and language
    * features for BAML.
    */
  private var _symbolTable = SymbolTable()

  def symbolTable: SymbolTable = this._symbolTable

  /** This rule parses some initial space and resets the symbol table. There are
    * cases where if the parser encounters a failure, it may restart parsing the
    * rules and thus re-run through declarations, generating spurious errors. In
    * this case, we reset the symbol table if the parser tries to re-parse the
    * file.
    */
  def InitialSpace: Rule0 = rule:
    WSS ~> (() => this._symbolTable = SymbolTable())

  /** Top level rule.
    *
    * Parses and produces the BAML file, which is also saved in the symbol
    * table.
    */
  def BAMLDSL: Rule1[BAMLFile] = rule:
    InitialSpace ~ zeroOrMore(TopLevelElementDeclaration) ~ EOI ~> (
      (elements: Seq[BAMLTopLevelElement]) =>
        val file = BAMLFile(elements)
        this._symbolTable = this._symbolTable.declareFile(file)
        file
    )

  def TopLevelElementDeclaration: Rule1[BAMLTopLevelElement] = rule:
    ClassDeclaration | EnumDeclaration | ClientDeclaration | FunctionDeclaration

  // ** Types

  /** Declaration of a class. The semantic actions use the enter/exit methods
    * of the symbol table: the class is constructed by the symbol table from
    * the fields that have been added to it. Checks for fields are performed in
    * the ClassField rule.
    *
    * A class is added to the symbol table only after its fields have been
    * parsed, so its fields cannot refer to the class itself.
    *
    * The rule also adds a document symbol for the class, with its fields as
    * children.
    */
  def ClassDeclaration: Rule1[BAMLClassDeclaration] = rule:
    `class` ~ ClassDeclarationHeader ~ `{` ~ zeroOrMore(ClassField) ~ `}` ~> (
      (
          classKeyword: Token[String],
          nameToken: Token[Name],
          openingBrace: Token[String],
          fieldTokens: Seq[Token[Name]],
          closingBrace: Token[String]
      ) =>
        val newClass = this._symbolTable.exitCurrentClass()
        this._symbolTable = this._symbolTable.addDeclaration(nameToken, newClass)
        val fullRange =
          VRange(classKeyword.vscRange.start, closingBrace.vscRange.end)
        val declarationBlock = BAMLDeclarationBlockSymbol(
          classKeyword,
          nameToken,
          SymbolKind.Class,
          fieldTokens.toList,
          SymbolKind.Field,
          fullRange
        )
        this._symbolTable =
          this._symbolTable.addDeclarationBlock(declarationBlock)
        newClass
    )

  /** Header of a class declaration (excluding the `class` keyword).
    */
  def ClassDeclarationHeader: Rule1[Token[Name]] = rule:
    Identifier ~> ((nameToken: Token[Name]) =>
      this._symbolTable = this._symbolTable.enterCurrentClass(nameToken)
      nameToken
    )

  /** Field declaration.
    *
    * This rule assumes the symbol table has already "entered" a class. The
    * addMemberToCurrentDeclaration method checks that the field has not been
    * declared already, producing a diagnostic.
    *
    * The semantics is all performed inside the symbol table: the rule only
    * produces the token of the name of the field, used for document symbols.
    */
  def ClassField: Rule1[Token[Name]] = rule:
    Identifier ~ Type ~ Attributes ~> (
      (
          nameToken: Token[Name],
          fieldType: BAMLType,
          optionalAlias: Option[Token[BAMLStringValue]],
          optionalDescription: Option[Token[BAMLStringValue]]
      ) =>
        val newField = BAMLClassField(
          nameToken.elem,
          fieldType,
          optionalAlias.map(_.elem),
          optionalDescription.map(_.elem)
        )
        this._symbolTable =
          this._symbolTable.addMemberToCurrentDeclaration(nameToken, newField)
        nameToken
    )

  /** Declaration of an enum. It works as the class case, w.r.t. the way the
    * enum and its values are constructed. It also adds a document symbol for
    * the enum, with its values as children.
    */
  def EnumDeclaration: Rule1[BAMLEnumDeclaration] = rule:
    `enum` ~ EnumDeclarationHeader ~ `{` ~ oneOrMore(EnumValue) ~ `}` ~> (
      (
          enumKeyword: Token[String],
          nameToken: Token[Name],
          openingBrace: Token[String],
          valueTokens: Seq[Token[Name]],
          closingBrace: Token[String]
      ) =>
        val newEnum = this._symbolTable.exitCurrentEnum()
        this._symbolTable = this._symbolTable.addDeclaration(nameToken, newEnum)
        val fullRange =
          VRange(enumKeyword.vscRange.start, closingBrace.vscRange.end)
        val declarationBlock = BAMLDeclarationBlockSymbol(
          enumKeyword,
          nameToken,
          SymbolKind.Enum,
          valueTokens.toList,
          SymbolKind.EnumMember,
          fullRange
        )
        this._symbolTable =
          this._symbolTable.addDeclarationBlock(declarationBlock)
        newEnum
    )

  /** Header of an enum declaration (excluding the `enum` keyword).
    */
  def EnumDeclarationHeader: Rule1[Token[Name]] = rule:
    Identifier ~> ((nameToken: Token[Name]) =>
      this._symbolTable = this._symbolTable.enterCurrentEnum(nameToken)
      nameToken
    )

  /** Enum value declaration. As for fields, the rule only produces the token of
    * the name of the value.
    */
  def EnumValue: Rule1[Token[Name]] = rule:
    Identifier ~ Attributes ~> (
      (
          nameToken: Token[Name],
          optionalAlias: Option[Token[BAMLStringValue]],
          optionalDescription: Option[Token[BAMLStringValue]]
      ) =>
        val newValue = BAMLEnumValue(
          nameToken.elem,
          optionalAlias.map(_.elem),
          optionalDescription.map(_.elem)
        )
        this._symbolTable =
          this._symbolTable.addMemberToCurrentDeclaration(nameToken, newValue)
        nameToken
    )

  /** The attributes of a member, i.e. an optional alias followed by an optional
    * description.
    */
  def Attributes
      : Rule2[Option[Token[BAMLStringValue]], Option[Token[BAMLStringValue]]] =
    rule:
      optional(AliasAttribute) ~ optional(DescriptionAttribute)

  def AliasAttribute: Rule1[Token[BAMLStringValue]] = rule:
    `@alias` ~ `(` ~ StringLiteralRule ~ `)` ~> (
      (_, _, alias: Token[BAMLStringValue], _) => alias
    )

  def DescriptionAttribute: Rule1[Token[BAMLStringValue]] = rule:
    `@description` ~ `(` ~ StringLiteralRule ~ `)` ~> (
      (_, _, description: Token[BAMLStringValue], _) => description
    )

  /** A type is a base type, followed by any number of `?` and `[]`. Suffixes
    * are applied from left to right, e.g. `int?[]` is a list of optional ints.
    *
    * Constructing the type fails the parser if the model forbids it (e.g.,
    * `int[]?`, an optional list).
    */
  def Type: Rule1[BAMLType] = rule:
    BaseType ~ zeroOrMore(OptionalTypeSuffix | ListTypeSuffix) ~> (
      (baseType: BAMLType, suffixes: Seq[Token[String]]) =>
        val tryType = Try:
          suffixes.foldLeft(baseType): (currentType, suffix) =>
            suffix.rep match
              case "?" => BAMLOptionalType(currentType)
              case _   => BAMLListType(currentType)
        tryType.getOrFailParser
    )

  def BaseType: Rule1[BAMLType] = rule:
    PrimitiveType | TypeReference

  def PrimitiveType: Rule1[BAMLPrimitiveType] = rule:
    (`bool` | `int` | `float` | `string` | `null`) ~> (
      (typeToken: Token[BAMLPrimitiveType]) => typeToken.elem
    )

  /** A reference to a previously declared class or enum.
    *
    * If the name has not been declared as a type, the parser fails.
    *
    * The semantic action of this rule needs to be changed for Exercise 1.
    */
  def TypeReference: Rule1[BAMLTypeReference] = rule:
    Identifier ~> ((nameToken: Token[Name]) =>
      this._symbolTable = this._symbolTable.addReference(nameToken)
      this._symbolTable = this._symbolTable.ensureNameIsType(nameToken)
      val tryResult = this._symbolTable.resolveType(nameToken.elem)
      tryResult.getOrFailParser
    )

  // ** Clients

  /** Declaration of a client. Constructing it fails the parser if there is no
    * `model` option with a string value.
    *
    * The rule also adds a document symbol for the client, with its options as
    * children.
    */
  def ClientDeclaration: Rule1[BAMLClientDeclaration] = rule:
    `client` ~ `<` ~ `llm` ~ `>` ~ Identifier ~ `{` ~
      `provider` ~ ProviderRule ~
      ClientOptions ~
      `}` ~> (
        (
            clientKeyword: Token[String],
            _,
            _,
            _,
            nameToken: Token[Name],
            openingBrace: Token[String],
            providerKeyword: Token[String],
            provider: Token[BAMLProvider],
            optionTokens: Seq[Token[BAMLClientOption]],
            closingBrace: Token[String]
        ) =>
          val options = optionTokens.map(optionToken => optionToken.elem)
          val tryNewClient =
            Try(BAMLClientDeclaration(nameToken.elem, provider.elem, options))
          val tryResult = tryNewClient.map: newClient =>
            this._symbolTable =
              this._symbolTable.addDeclaration(nameToken, newClient)
            val fullRange =
              VRange(clientKeyword.vscRange.start, closingBrace.vscRange.end)
            val declarationBlock = BAMLDeclarationBlockSymbol(
              clientKeyword,
              nameToken,
              SymbolKind.Object,
              optionTokens.toList,
              SymbolKind.Property,
              fullRange
            )
            this._symbolTable =
              this._symbolTable.addDeclarationBlock(declarationBlock)
            newClient
          tryResult.getOrFailParser
      )

  /** The options block of a client.
    */
  def ClientOptions: Rule1[Seq[Token[BAMLClientOption]]] = rule:
    `options` ~ `{` ~ zeroOrMore(ClientOption) ~ `}` ~> (
      (
          optionsKeyword: Token[String],
          openingBrace: Token[String],
          options: Seq[Token[BAMLClientOption]],
          closingBrace: Token[String]
      ) => options
    )

  /** A client option. The option is wrapped in the token of its key, so that
    * its position can be used for document symbols.
    */
  def ClientOption: Rule1[Token[BAMLClientOption]] = rule:
    Identifier ~ ValueRule ~> (
      (keyToken: Token[Name], valueToken: Token[BAMLValue]) =>
        keyToken.map(key => BAMLClientOption(key, valueToken.elem))
    )

  /** A value, i.e., a literal or a reference to an environment variable. Since
    * tokens are covariant, a token of any specific value is a
    * Token[BAMLValue].
    */
  def ValueRule: Rule1[Token[BAMLValue]] = rule:
    StringLiteralRule | FloatLiteralRule | IntLiteralRule | BoolLiteralRule |
      EnvVariableRule

  // ** Functions

  /** Declaration of a function. Constructing it fails the parser if the name
    * does not start with an uppercase letter, or if two parameters have the
    * same name.
    *
    * The rule also adds a document symbol for the function, with its
    * parameters as children.
    */
  def FunctionDeclaration: Rule1[BAMLFunctionDeclaration] = rule:
    `function` ~ Identifier ~
      `(` ~ oneOrMore(Parameter).separatedBy(`,`) ~ `)` ~ `->` ~ Type ~ `{` ~
      `client` ~ ClientReference ~
      `prompt` ~ BlockStringRule ~
      `}` ~> (
        (
            functionKeyword: Token[String],
            nameToken: Token[Name],
            _,
            parameterTokens: Seq[Token[BAMLParameter]],
            _,
            arrow: Token[String],
            returnType: BAMLType,
            openingBrace: Token[String],
            clientKeyword: Token[String],
            client: BAMLClientReference,
            promptKeyword: Token[String],
            prompt: Token[BAMLPrompt],
            closingBrace: Token[String]
        ) =>
          val parameters =
            parameterTokens.map(parameterToken => parameterToken.elem)
          val tryNewFunction = Try(
            BAMLFunctionDeclaration(
              nameToken.elem,
              parameters,
              returnType,
              client,
              prompt.elem
            )
          )
          val tryResult = tryNewFunction.map: newFunction =>
            this._symbolTable =
              this._symbolTable.addDeclaration(nameToken, newFunction)
            val fullRange =
              VRange(functionKeyword.vscRange.start, closingBrace.vscRange.end)
            val declarationBlock = BAMLDeclarationBlockSymbol(
              functionKeyword,
              nameToken,
              SymbolKind.Function,
              parameterTokens.toList,
              SymbolKind.Variable,
              fullRange
            )
            this._symbolTable =
              this._symbolTable.addDeclarationBlock(declarationBlock)
            newFunction
          tryResult.getOrFailParser
      )

  /** A parameter of a function. The parameter is wrapped in the token of its
    * name, so that its position can be used for document symbols.
    */
  def Parameter: Rule1[Token[BAMLParameter]] = rule:
    Identifier ~ `:` ~ Type ~> (
      (nameToken: Token[Name], _, parameterType: BAMLType) =>
        nameToken.map(name => BAMLParameter(name, parameterType))
    )

  /** A reference to a previously declared client.
    *
    * If the name has not been declared as a client, the parser fails.
    *
    * The semantic action of this rule needs to be changed for Exercise 1.
    */
  def ClientReference: Rule1[BAMLClientReference] = rule:
    Identifier ~> ((nameToken: Token[Name]) =>
      this._symbolTable = this._symbolTable.addReference(nameToken)
      this._symbolTable = this._symbolTable.ensureNameIsClient(nameToken)
      val tryResult = this._symbolTable.resolveClient(nameToken.elem)
      tryResult.getOrFailParser
    )

end BAMLRules

/** The actual parser, which simply implements the constructor taking a parser
  * input (i.e., a string).
  */
case class BAMLParser(val input: ParserInput) extends BAMLRules
