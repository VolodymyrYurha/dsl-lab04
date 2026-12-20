package ch.usi.si.maise.edsl.baml.externalDSL

import org.scalatest.*
import matchers.*

import org.scalatest.wordspec.AnyWordSpec
import ch.usi.si.maise.edsl.baml.model.*
import ch.usi.si.maise.edsl.baml.model.BAMLPrimitiveType.*
import scala.util.Success
import scala.util.Failure
import org.parboiled2.ParseError
import org.parboiled2.RuleTrace
import org.parboiled2.RuleTrace.Fail
import facades.vscode.mod.SymbolKind

/** This suite tests the parser combinators for the syntax of the BAML
  * language, with semantic actions, and the diagnostics produced by the symbol
  * table. The test descriptions obtained by running the tests should be more
  * than enough.
  *
  * Some of these tests describe the behavior of the template: if an exercise
  * asks you to change that behavior (e.g., to turn a parser failure into a
  * diagnostic), update the corresponding tests accordingly.
  */
class ParserTests extends AnyWordSpec with should.Matchers with TestUtils:

  val fieldsWithPrimitiveTypes = List(
    BAMLClassField(Name("name"), StringType),
    BAMLClassField(Name("age"), BAMLOptionalType(IntType)),
    BAMLClassField(Name("scores"), BAMLListType(FloatType)),
    BAMLClassField(Name("flags"), BAMLListType(BAMLOptionalType(BoolType))),
    BAMLClassField(Name("matrix"), BAMLListType(BAMLListType(IntType))),
    BAMLClassField(Name("nothing"), NullType, Some(BAMLStringValue("none"))),
    BAMLClassField(
      Name("bio"),
      BAMLOptionalType(StringType),
      Some(BAMLStringValue("biography")),
      Some(BAMLStringValue("A short bio, max 200 chars."))
    )
  )

  val classesWithPrimitiveTypes = List(
    BAMLClassDeclaration(Name("Empty"))
  ) ++ fieldsWithPrimitiveTypes.map: field =>
    BAMLClassDeclaration(Name("Composed"), Seq(field))
  ++ List(BAMLClassDeclaration(Name("Composed"), fieldsWithPrimitiveTypes))

  def classDeclarationTest(classDecl: BAMLClassDeclaration) =
    val parser = BAMLParser(classDecl.rep)
    val result = parser.ClassDeclaration.run()
    checkResultAndCursor(classDecl.rep, result, parser, true)
    inside(result):
      case Success(parsedClass) =>
        parsedClass should equal(classDecl)
    parser.symbolTable.resolveType(classDecl.name) should equal(
      Success(BAMLClassReference(classDecl.name))
    )
    parser.symbolTable.diagnostics shouldBe empty

  val enumValues = List(
    BAMLEnumValue(Name("Junior")),
    BAMLEnumValue(Name("Senior"), Some(BAMLStringValue("experienced"))),
    BAMLEnumValue(Name("Lead"), None, Some(BAMLStringValue("leads a team"))),
    BAMLEnumValue(
      Name("Staff"),
      Some(BAMLStringValue("staff")),
      Some(BAMLStringValue("above senior"))
    )
  )

  val enums = enumValues.map: value =>
    BAMLEnumDeclaration(Name("Composed"), Seq(value))
  ++ List(BAMLEnumDeclaration(Name("Seniority"), enumValues))

  def enumDeclarationTest(enumDecl: BAMLEnumDeclaration) =
    val parser = BAMLParser(enumDecl.rep)
    val result = parser.EnumDeclaration.run()
    checkResultAndCursor(enumDecl.rep, result, parser, true)
    inside(result):
      case Success(parsedEnum) =>
        parsedEnum should equal(enumDecl)
    parser.symbolTable.resolveType(enumDecl.name) should equal(
      Success(BAMLEnumReference(enumDecl.name))
    )
    parser.symbolTable.diagnostics shouldBe empty

  val modelOption = BAMLClientOption(Name("model"), BAMLStringValue("gpt-4o"))

  val otherClientOptions = List(
    BAMLClientOption(Name("api_key"), BAMLEnvVariable(Name("OPENAI_API_KEY"))),
    BAMLClientOption(Name("temperature"), BAMLFloatValue(0.7)),
    BAMLClientOption(Name("max_tokens"), BAMLIntValue(1024)),
    BAMLClientOption(Name("stream"), BAMLBoolValue(true)),
    BAMLClientOption(
      Name("base_url"),
      BAMLStringValue("http://localhost:11434/v1")
    )
  )

  val clients = BAMLProvider.values.toList.map: provider =>
    BAMLClientDeclaration(Name("Client"), provider, Seq(modelOption))
  ++ otherClientOptions.map: option =>
    BAMLClientDeclaration(
      Name("Client"),
      BAMLProvider.Anthropic,
      Seq(modelOption, option)
    )
  ++ List(
    BAMLClientDeclaration(
      Name("Client"),
      BAMLProvider.OpenAIGeneric,
      otherClientOptions ++ Seq(modelOption)
    )
  )

  def clientDeclarationTest(clientDecl: BAMLClientDeclaration) =
    val parser = BAMLParser(clientDecl.rep)
    val result = parser.ClientDeclaration.run()
    checkResultAndCursor(clientDecl.rep, result, parser, true)
    inside(result):
      case Success(parsedClient) =>
        parsedClient should equal(clientDecl)
    parser.symbolTable.resolveClient(clientDecl.name) should equal(
      Success(BAMLClientReference(clientDecl.name))
    )
    parser.symbolTable.resolveType(clientDecl.name) should not be successful

  /** Declarations that are available to the declarations referring to other
    * types or clients.
    */
  val referencedDeclarations =
    "enum Seniority { Junior Senior }\nclass Education { school string }\n" +
      "client<llm> MyModel { provider openai options { model \"gpt-4o\" } }\n"

  /** Fields that refer to declared types, paired with the type name they refer
    * to.
    */
  val fieldsWithReferences = List(
    BAMLClassField(
      Name("level"),
      BAMLEnumReference(Name("Seniority"))
    ) -> "Seniority",
    BAMLClassField(
      Name("education"),
      BAMLListType(BAMLClassReference(Name("Education")))
    ) -> "Education",
    BAMLClassField(
      Name("previous"),
      BAMLOptionalType(BAMLClassReference(Name("Education")))
    ) -> "Education"
  )

  /** Parses a declaration after the referenced declarations, and checks that
    * it is the last element of the resulting file.
    */
  def declarationWithReferencesTest(declaration: BAMLDeclaration) =
    val file = referencedDeclarations + declaration.rep
    val parser = BAMLParser(file)
    val result = parser.BAMLDSL.run()
    checkResultAndCursor(file, result, parser, true)
    inside(result):
      case Success(parsedFile) =>
        parsedFile.elements.last should equal(declaration)
        parser.symbolTable.bamlFile should equal(Some(parsedFile))
    parser.symbolTable.diagnostics shouldBe empty

  val clientReference = BAMLClientReference(Name("MyModel"))

  val functions = List(
    BAMLFunctionDeclaration(
      Name("Extract"),
      Seq(BAMLParameter(Name("text"), StringType)),
      BAMLClassReference(Name("Education")),
      clientReference,
      BAMLPrompt("Extract: {{ text }}")
    ),
    BAMLFunctionDeclaration(
      Name("Classify"),
      Seq(
        BAMLParameter(Name("text"), StringType),
        BAMLParameter(Name("hints"), BAMLListType(StringType))
      ),
      BAMLOptionalType(BAMLEnumReference(Name("Seniority"))),
      clientReference,
      BAMLPrompt(
        "\n    Classify \"{{ text }}\".\n    {{ ctx.output_format }}\n  "
      )
    ),
    BAMLFunctionDeclaration(
      Name("Summarize"),
      Seq(BAMLParameter(Name("texts"), BAMLListType(StringType))),
      StringType,
      clientReference,
      BAMLPrompt("")
    )
  )

  /** Checks that parsing the whole BAML file fails with the expected semantic
    * error message.
    */
  def semanticFailureTest(file: String, expectedMessage: String) =
    val parser = BAMLParser(file)
    val result = parser.BAMLDSL.run()
    result should not be successful
    inside(result):
      case Failure(ParseError(_, _, RuleTrace(_, Fail(actualMessage)) :: _)) =>
        actualMessage.replaceAll("\\[|\\]", "") should startWith(
          expectedMessage
        )

  val constraintViolations = List(
    "class A { xs int[]? }" ->
      "requirement failed: list types cannot be optional",
    "client<llm> C { provider openai options { temperature 0.5 } }" ->
      "requirement failed: a client must have a model option with a string value"
  )

  def referenceDiagnosticsTest(
      file: String,
      expected: List[ExpectedDiagnostic]
  ) =
    val parser = BAMLParser(file)
    val result = parser.BAMLDSL.run()
    result should not be successful
    inside(result):
      case Failure(ParseError(_, _, RuleTrace(_, Fail(actualMessage)) :: _)) =>
        actualMessage.replaceAll("\\[|\\]", "") should startWith(
          "Failure to Ignore"
        )
    val actual = parser.symbolTable.diagnostics.map: diagnostic =>
      ExpectedDiagnostic(
        diagnostic.message,
        diagnostic.range.start.line.toInt,
        diagnostic.range.start.character.toInt,
        diagnostic.range.end.character.toInt
      )
    actual should equal(expected)

  val invalidReferences = List(
    "class A { b B }" ->
      List(ExpectedDiagnostic("type name B has not been defined", 0, 12, 13)),
    "class Node { next Node? }" ->
      List(
        ExpectedDiagnostic("type name Node has not been defined", 0, 18, 22)
      ),
    "class A { b B }\nclass B { x int }" ->
      List(ExpectedDiagnostic("type name B has not been defined", 0, 12, 13)),
    "client<llm> A { provider openai options { model \"gpt-4o\" } }\nclass B { c A }" ->
      List(ExpectedDiagnostic("Name A is not a type", 1, 12, 13))
  )

  val functionWithModel =
    "client<llm> MyModel { provider openai options { model \"gpt-4o\" } }\n"

  val invalidFunctions = List(
    s"${functionWithModel}function f(x: int) -> int { client MyModel prompt #\"x\"# }" ->
      "requirement failed: function names must start with an uppercase letter",
    s"${functionWithModel}function F(x: int, x: string) -> int { client MyModel prompt #\"x\"# }" ->
      "requirement failed: parameter names must be distinct"
  )

  val invalidFunctionReferences = List(
    "function F(x: int) -> int { client C prompt #\"x\"# }" ->
      List(ExpectedDiagnostic("client name C has not been defined", 0, 35, 36)),
    "class C { x int }\nfunction F(x: int) -> int { client C prompt #\"x\"# }" ->
      List(ExpectedDiagnostic("Name C is not a client", 1, 35, 36)),
    s"${functionWithModel}function F(x: Resume) -> int { client MyModel prompt #\"x\"# }" ->
      List(
        ExpectedDiagnostic("type name Resume has not been defined", 1, 14, 20)
      ),
    s"${functionWithModel}function F(x: int) -> int { client MyModel prompt #\"x\"# }\nclass A { f F }" ->
      List(ExpectedDiagnostic("Name F is not a type", 2, 12, 13))
  )

  val files = List(
    BAMLFile(Seq()),
    BAMLFile(
      Seq(
        BAMLEnumDeclaration(Name("Seniority"), enumValues),
        BAMLClassDeclaration(Name("Education"), fieldsWithPrimitiveTypes),
        BAMLClassDeclaration(Name("Resume"), fieldsWithReferences.map(_._1)),
        clients.last.copy(name = Name("MyModel"))
      ) ++ functions
    )
  )

  def fileTest(file: BAMLFile) =
    val parser = BAMLParser(file.rep)
    val result = parser.BAMLDSL.run()
    checkResultAndCursor(file.rep, result, parser, true)
    inside(result):
      case Success(parsedFile) =>
        parsedFile should equal(file)
    parser.symbolTable.diagnostics shouldBe empty

  /** A diagnostic expected from the symbol table: its message, and the range
    * of the token it is positioned on (0-based, as in vscode).
    */
  case class ExpectedDiagnostic(
      message: String,
      line: Int,
      startCharacter: Int,
      endCharacter: Int
  )

  /** Checks that the file is parsed successfully, and that the symbol table
    * contains exactly the expected diagnostics.
    */
  def diagnosticsTest(file: String, expected: List[ExpectedDiagnostic]) =
    val parser = BAMLParser(file)
    val result = parser.BAMLDSL.run()
    result shouldBe successful
    val actual = parser.symbolTable.diagnostics.map: diagnostic =>
      ExpectedDiagnostic(
        diagnostic.message,
        diagnostic.range.start.line.toInt,
        diagnostic.range.start.character.toInt,
        diagnostic.range.end.character.toInt
      )
    actual.sortBy(_.line) should equal(expected)

  val redeclarations = List(
    "class A { x int }\nclass A { y int }" ->
      List(ExpectedDiagnostic("name A has been already declared", 1, 6, 7)),
    "enum A { X }\nclass A { x int }" ->
      List(ExpectedDiagnostic("name A has been already declared", 1, 6, 7)),
    "class Model { x int }\nclient<llm> Model { provider openai options { model \"gpt-4o\" } }" ->
      List(
        ExpectedDiagnostic("name Model has been already declared", 1, 12, 17)
      ),
    s"class F { x int }\n${functionWithModel}function F(x: int) -> int { client MyModel prompt #\"x\"# }" ->
      List(ExpectedDiagnostic("name F has been already declared", 2, 9, 10)),
    "class A {\n  name string\n  age int\n  name int\n  name float\n}" ->
      List(
        ExpectedDiagnostic(
          "member name has been already declared in A",
          3,
          2,
          6
        ),
        ExpectedDiagnostic(
          "member name has been already declared in A",
          4,
          2,
          6
        )
      ),
    "enum Level {\n  JUNIOR\n  SENIOR\n  JUNIOR\n}" ->
      List(
        ExpectedDiagnostic(
          "member JUNIOR has been already declared in Level",
          3,
          2,
          8
        )
      )
  )

  "The BAML parser with semantic actions" when:

    "parsing class declarations with primitive types" should:
      classesWithPrimitiveTypes.foreach: (classDecl) =>
        s"recognize the `${classDecl.testRep}` class declaration correctly, reconstruct semantic model object, and declare it in the symbol table" in:
          classDeclarationTest(classDecl)

    "parsing enum declarations" should:
      enums.foreach: (enumDecl) =>
        s"recognize the `${enumDecl.testRep}` enum declaration correctly, reconstruct semantic model object, and declare it in the symbol table" in:
          enumDeclarationTest(enumDecl)

    "parsing client declarations" should:
      clients.foreach: (clientDecl) =>
        s"recognize the `${clientDecl.testRep}` client declaration correctly, reconstruct semantic model object, and declare it in the symbol table" in:
          clientDeclarationTest(clientDecl)

    "parsing class declarations with references to declared types" should:
      fieldsWithReferences.foreach: (field, _) =>
        s"recognize a class with field `${field.rep}` when the referred types have been declared upfront, and reconstruct semantic model object" in:
          declarationWithReferencesTest(
            BAMLClassDeclaration(Name("Resume"), Seq(field))
          )

    "parsing function declarations" should:
      functions.foreach: (functionDecl) =>
        s"recognize the `${functionDecl.testRep}` function declaration when its types and client have been declared upfront, and reconstruct semantic model object" in:
          declarationWithReferencesTest(functionDecl)

    "parsing BAML files" should:
      files.zipWithIndex.foreach: (file, index) =>
        s"recognize the BAML file number ${index + 1} correctly, reconstruct semantic model object, and save it in the symbol table" in:
          fileTest(file)

    "parsing declarations violating the constraints of the model" should:
      constraintViolations.foreach: (file, expectedMessage) =>
        s"fail to recognize `${file.replace("\n", "\\n")}` with proper message" in:
          semanticFailureTest(file, expectedMessage)

    "parsing references to undeclared types, to the declared class itself, to types declared later, or to clients" should:
      invalidReferences.foreach: (file, expectedDiagnostics) =>
        s"fail to recognize `${file.replace("\n", "\\n")}` and produce a diagnostic on the wrong reference" in:
          referenceDiagnosticsTest(file, expectedDiagnostics)

    "parsing invalid function declarations" should:
      invalidFunctions.foreach: (file, expectedMessage) =>
        s"fail to recognize `${file.replace("\n", "\\n")}` with proper message" in:
          semanticFailureTest(file, expectedMessage)

    "parsing function declarations with wrong references to types or clients" should:
      invalidFunctionReferences.foreach: (file, expectedDiagnostics) =>
        s"fail to recognize `${file.replace("\n", "\\n")}` and produce a diagnostic on the wrong reference" in:
          referenceDiagnosticsTest(file, expectedDiagnostics)

    "parsing redeclared names or members" should:
      redeclarations.foreach: (file, expectedDiagnostics) =>
        s"recognize `${file.replace("\n", "\\n")}` and produce ${expectedDiagnostics.size} diagnostic(s) on the redeclared name" in:
          diagnosticsTest(file, expectedDiagnostics)
      "keep only the first declaration of a redeclared member" in:
        val parser = BAMLParser("class A { x int x string }")
        inside(parser.BAMLDSL.run()):
          case Success(parsedFile) =>
            parsedFile.elements should equal(
              Seq(
                BAMLClassDeclaration(
                  Name("A"),
                  Seq(BAMLClassField(Name("x"), IntType))
                )
              )
            )

end ParserTests

/** Add further tests in this class.
  */
class AdditionalParserTests extends AnyWordSpec with should.Matchers with TestUtils:

  val fileWithReferences =
    "client<llm> M { provider openai options { model \"gpt-4o\" } }\n" +
      "class A { x int }\n" +
      "class B { a A }\n" +
      "function F(x: B) -> A { client M prompt #\"A\"# }"

  "The BAML parser" when:
    "parsing a file with references to types and clients" should:
      "record the token of every reference, and not the words in prompts" in:
        val parser = BAMLParser(fileWithReferences)
        parser.BAMLDSL.run() shouldBe successful
        val actual = parser.symbolTable.references.reverse.map: token =>
          (token.rep, token.vscPos.line.toInt, token.vscPos.character.toInt)
        actual should equal(
          List(("A", 2, 12), ("B", 3, 14), ("A", 3, 20), ("M", 3, 31))
        )

      "record the token of every declared name" in:
        val parser = BAMLParser(fileWithReferences)
        parser.BAMLDSL.run() shouldBe successful
        val actual = List("M", "A", "B", "F").map: name =>
          parser.symbolTable.nameToDefinition
            .get(Name(name))
            .map: token =>
              (token.vscPos.line.toInt, token.vscPos.character.toInt)
        actual should equal(
          List(Some((0, 12)), Some((1, 6)), Some((2, 6)), Some((3, 9)))
        )

      "keep the first declaration of a redeclared name" in:
        val parser = BAMLParser("class A { x int }\nclass A { y int }")
        parser.BAMLDSL.run() shouldBe successful
        parser.symbolTable.nameToDefinition
          .get(Name("A"))
          .map(_.vscPos.line.toInt) should equal(Some(0))

      "return the references to a name in order of appearance" in:
        val parser = BAMLParser(fileWithReferences)
        parser.BAMLDSL.run() shouldBe successful
        val actual = parser.symbolTable.referencesTo(Name("A")).map: token =>
          (token.vscPos.line.toInt, token.vscPos.character.toInt)
        actual should equal(List((2, 12), (3, 20)))

      "recognize the names declared as classes, enums, or clients" in:
        val parser = BAMLParser(fileWithReferences + "\nenum E { X }")
        parser.BAMLDSL.run() shouldBe successful
        val actual = List("M", "A", "B", "E", "F", "x", "Z").map: name =>
          parser.symbolTable.isTypeOrClient(Name(name))
        actual should equal(List(true, true, true, true, false, false, false))

    "parsing a file with declarations" should:
      "record a document symbol for every declaration, with its members as children" in:
        val parser = BAMLParser(fileWithReferences + "\nenum E { X Y }")
        parser.BAMLDSL.run() shouldBe successful
        // the symbols are prepended, so the last declaration comes first
        val actual = parser.symbolTable.symbols.map: symbol =>
          (
            symbol.name,
            symbol.detail,
            symbol.kind,
            symbol.children.toList.map(child => child.name)
          )
        actual should equal(
          List(
            ("E", "enum", SymbolKind.Enum, List("X", "Y")),
            ("F", "function", SymbolKind.Function, List("x")),
            ("B", "class", SymbolKind.Class, List("a")),
            ("A", "class", SymbolKind.Class, List("x")),
            ("M", "client", SymbolKind.Object, List("model"))
          )
        )

      "use the whole declaration as range, and the name as selection range" in:
        val parser = BAMLParser("class A {\n  x int\n}")
        parser.BAMLDSL.run() shouldBe successful
        val symbol = parser.symbolTable.symbols.head
        val positions = List(
          symbol.range.start,
          symbol.range.end,
          symbol.selectionRange.start,
          symbol.selectionRange.end,
          symbol.children.head.range.start
        )
        val actual = positions.map: position =>
          (position.line.toInt, position.character.toInt)
        actual should equal(List((0, 0), (2, 1), (0, 6), (0, 7), (1, 2)))

      "keep the symbols of the declarations before a parser failure" in:
        val parser = BAMLParser("class A { x int }\nclass B { y C }")
        parser.BAMLDSL.run() should not be successful
        parser.symbolTable.symbols.map(symbol => symbol.name) should equal(
          List("A")
        )

end AdditionalParserTests
