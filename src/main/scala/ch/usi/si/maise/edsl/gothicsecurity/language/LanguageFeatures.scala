package ch.usi.si.maise.edsl.gothicsecurity.language

import scala.util.Failure
import scala.util.Success
import scala.util.Try

import scala.scalajs.js.JSConverters.*
import scala.scalajs.js

import facades.vscode.mod.DocumentSymbolProvider
import facades.vscode.mod.TextDocument
import facades.vscode.mod.DiagnosticCollection
import facades.vscode.mod.Diagnostic
import facades.vscode.mod.DiagnosticSeverity
import facades.vscode.mod.Range
import facades.vscode.mod.CodeLensProvider
import facades.vscode.mod.CodeLens
import facades.vscode.mod.Command
import facades.vscode.mod.DefinitionProvider
import facades.vscode.mod.Location
import facades.vscode.mod.window
import facades.vscode.mod.languages.*

import ch.usi.si.maise.edsl.gothicsecurity.externalDSL.GothicSecurityDSLParser

import ch.usi.si.maise.edsl.gothicsecurity.model.StateMachine
import ch.usi.si.maise.edsl.gothicsecurity.model.Name
import org.parboiled2.ParseError
import org.parboiled2.ErrorFormatter

/** A module containing supported language features for the Gothic external DSL.
  */
object LanguageFeatures:

  lazy val diagnostics = createDiagnosticCollection("gothic")

  private var optionalParser: Option[GothicSecurityDSLParser] = None

  val parseAndRefreshDiagnostics = (textDocument: TextDocument) => 
    val text = textDocument.getText()
    this.optionalParser = Some(GothicSecurityDSLParser(text))
    optionalParser.foreach: parser =>
      val parserResult = parser.StateMachineDSL.run()
      refreshDiagnostics(textDocument, parserResult)

  /** A function that refreshes diagnostics for a given document.
    *
    * The function collects all the diagnostics in the symbolTable and adds
    * parsing errors from the parsing process.
    */
  val refreshDiagnostics =
    (textDocument: TextDocument, parserResult: Try[StateMachine]) => 
      optionalParser.foreach: parser =>
        val diagnosticsArray = parser.symbolTable.diagnostics.toJSArray
        parserResult match
          case Failure(e @ ParseError(pos, _, traces)) =>
            val errorMsg = parser.formatError(
              e,
              ErrorFormatter(
                showExpected = true,
                showPosition = false,
                showLine = false,
                showTraces = false,
                showFrameStartOffset = false
              )
            )
            val range = new Range(
              pos.line - 1,
              pos.column - 1,
              pos.line - 1,
              pos.column - 1
            );
            val diagnostic =
              Diagnostic(range, errorMsg, DiagnosticSeverity.Error);
            if !errorMsg.contains("Failure to Ignore") then
              diagnosticsArray += diagnostic
          case Failure(_)    => ()
          case Success(_) => ()
        diagnostics.set(textDocument.uri, diagnosticsArray);

  val GothicDocumentSymbolProvider =
    DocumentSymbolProvider((textDocument, cancellationResult) =>
      optionalParser
        .map: parser =>
          parser.symbolTable.symbols.toJSArray
        .getOrElse:
          Seq().toJSArray
    )

  /** An output channel used to display the results of the assertion executions.
    */
  lazy val assertionExecutionOutput =
    window.createOutputChannel("Gothic Security Assertions")

  /** Runs an assertion.
    *
    * This function is a generic JS function taking an argument and returning
    * 'undefined'. It needs to be declared in this way because it needs to be
    * passed to a method (the registerCommand) which will actually accept any
    * valid JS function as argument, so we cannot really write down a typesafe
    * version of this function.
    */
  def runAssertion: js.Function1[Any, Any] =
    (assertionHashcodeAsAny: Any) => 
      assertionHashcodeAsAny match
        case assertionHashCode: Int =>   
          optionalParser.foreach: parser =>
            // First, get the hashcode of the assertion to execute
            // find the assertion object on the symbol table
            val optKeyword2Assertion = parser.symbolTable.assertions.find: keyword2Assertion =>
              keyword2Assertion._2.hashCode == assertionHashCode
            optKeyword2Assertion.foreach: keyword2Assertion =>
              val (_, assertion) = keyword2Assertion
              val assertionResult = assertion.execute()
              val assertionResultMessage = assertionResult match 
                case Success(_) => "Success"
                case Failure(exception) => s"Failure: ${exception.getMessage()}"
              assertionExecutionOutput.appendLine(s"Assertion result: ${assertionResultMessage}")
              assertionExecutionOutput.show()

  def clearProblems: js.Function1[Any, Any] =
    (_: Any) => this.diagnostics.clear()

  val AssertionsCodeLensProvider = CodeLensProvider((textDocument, _) =>
    val result = this.optionalParser.toSeq.flatMap: parser =>
      parser.symbolTable.assertions.map: keyword2Assertion =>
        val (keyword, assertion) = keyword2Assertion
        val codeLens = CodeLens(keyword.vscRange)
        codeLens.command = Command(title = "Run assertion", command = "gothic.runAssertion")
        codeLens.command.get.setArgumentsVarargs(assertion.hashCode())
        codeLens
    result.toJSArray
  )

  val GothicDefinitionProvider =
    DefinitionProvider((textDocument, position, _) =>
      val result: Option[Location] = this.optionalParser.flatMap: parser =>
        val optWord = textDocument
          .getWordRangeAtPosition(position)
          .map: range =>
            textDocument.getText(range)
          .toOption
        val optDefinition = optWord.flatMap: word =>
          parser.symbolTable.nameToDefinition.get(Name(word))
        optDefinition.map: definitionToken =>
          Location(textDocument.uri, definitionToken.vscRange)
      result.orNull
    )

end LanguageFeatures
