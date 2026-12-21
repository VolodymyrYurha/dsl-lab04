package ch.usi.si.maise.edsl.baml.language

import scala.util.Failure
import scala.util.Success
import scala.util.Try

import scala.scalajs.js.JSConverters.*

import facades.vscode.mod.TextDocument
import facades.vscode.mod.DocumentSymbol
import facades.vscode.mod.DocumentSymbolProvider
import facades.vscode.mod.DefinitionProvider
import facades.vscode.mod.ReferenceProvider
import facades.vscode.mod.RenameProvider
import facades.vscode.mod.WorkspaceEdit
import facades.vscode.mod.CancellationToken
import facades.vscode.mod.Position
import facades.vscode.mod.Location
import facades.vscode.mod.Diagnostic
import facades.vscode.mod.DiagnosticSeverity
import facades.vscode.mod.Range
import facades.vscode.mod.window
import facades.vscode.mod.languages.*

import ch.usi.si.maise.edsl.baml.externalDSL.BAMLParser
import ch.usi.si.maise.edsl.baml.externalDSL.ParserFailures
import ch.usi.si.maise.edsl.baml.model.BAMLFile
import ch.usi.si.maise.edsl.baml.model.Name
import ch.usi.si.maise.edsl.common.Token

import org.parboiled2.ParseError
import org.parboiled2.ErrorFormatter

/** A module containing supported language features for the BAML external DSL.
  *
  * For now, it only supports diagnostics: the providers are placeholders.
  */
object BAMLLanguageFeatures:

  lazy val diagnostics = createDiagnosticCollection("baml")

  private var optionalParser: Option[BAMLParser] = None

  val parseAndRefreshDiagnostics = (textDocument: TextDocument) =>
    val text = textDocument.getText()
    this.optionalParser = Some(BAMLParser(text))
    optionalParser.foreach: parser =>
      val parserResult = parser.BAMLDSL.run()
      refreshDiagnostics(textDocument, parserResult)

  /** A function that refreshes diagnostics for a given document.
    *
    * The function collects all the diagnostics in the symbolTable and adds
    * parsing errors from the parsing process.
    */
  val refreshDiagnostics =
    (textDocument: TextDocument, parserResult: Try[BAMLFile]) =>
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
            
            // failureToIgnore moveed to a separate constant. So we can reuse it to hide the error from diagnostics
            if !errorMsg.contains(ParserFailures.failureToIgnore) then
              diagnosticsArray += diagnostic
          case Failure(_) => ()
          case Success(_) => ()
        diagnostics.set(textDocument.uri, diagnosticsArray);

  val BAMLDocumentSymbolProvider =
    DocumentSymbolProvider((textDocument, cancellationResult) =>
      optionalParser match
        case Some(parser) => parser.symbolTable.symbols.toJSArray
        case None         => Seq[DocumentSymbol]().toJSArray
    )

  /** An output channel that you can use for logs.
    */
  lazy val bamlOutputChannel =
    window.createOutputChannel("BAML Output Channel")

  private def isAtPosition(token: Token[Name], position: Position): Boolean =
    token.vscPos.line == position.line &&
      token.vscPos.character <= position.character &&
      position.character <= token.vscEndPos.character

  /** Exercise 3.
    */
  val BAMLDefinitionProvider =
    DefinitionProvider((textDocument, position, _) =>
      val result: Option[Location] = this.optionalParser.flatMap: parser =>
        val optReference = parser.symbolTable.references.find: reference =>
          isAtPosition(reference, position)
        val optDefinition = optReference.flatMap: reference =>
          parser.symbolTable.nameToDefinition.get(reference.elem)
        optDefinition.map: definitionToken =>
          Location(textDocument.uri, definitionToken.vscRange)
      result.orNull
    )

  val BAMLReferenceProvider =
    ReferenceProvider((textDocument, position, _, _) =>
      val result = this.optionalParser.toSeq.flatMap: parser =>
        val symbolTable = parser.symbolTable
        val declarations = symbolTable.nameToDefinition.values.toList
        val optToken = (symbolTable.references ++ declarations).find: token =>
          isAtPosition(token, position)
        val tokens = optToken.toList.flatMap: token =>
          if symbolTable.isTypeOrClient(token.elem) then
            declarations.filter(declaration => declaration.elem == token.elem) ++
              symbolTable.referencesTo(token.elem)
          else List()
        tokens.map: token =>
          Location(textDocument.uri, token.vscRange)
      result.toJSArray
    )

  /** Finds the class, enum, or client at the given position. It throws an
    * exception if there is none, so that the rename is refused.
    */
  private def tokenToRename(
      parser: BAMLParser,
      position: Position
  ): Token[Name] =
    val symbolTable = parser.symbolTable
    if symbolTable.bamlFile.isEmpty then
      throw new Exception("Fix the errors in the file before renaming")

    val declarations = symbolTable.nameToDefinition.values.toList
    val optToken = (symbolTable.references ++ declarations).find: token =>
      isAtPosition(token, position) && symbolTable.isTypeOrClient(token.elem)
    optToken match
      case Some(token) => token
      case None =>
        throw new Exception("Only classes, enums, and clients can be renamed")

  // Exercise 5A

  // Runs when the user presses Enter in the rename box: it returns the edit 
  // that replaces the declaration and all the references with the new name.
  private val provideRenameEdits =
    (
        textDocument: TextDocument,
        position: Position,
        newName: String,
        cancellationToken: CancellationToken
    ) =>
      this.optionalParser match
        case Some(parser) =>
          val symbolTable = parser.symbolTable
          val name = tokenToRename(parser, position).elem
          val declaration = symbolTable.nameToDefinition(name)
          val tokens = declaration :: symbolTable.referencesTo(name)
          val edit = WorkspaceEdit()
          tokens.foreach: token =>
            edit.replace(textDocument.uri, token.vscRange, newName)
          edit
        case None => throw new Exception("The file has not been parsed yet")

  // Runs when the user presses F2: it returns the range of the name to rename,
  // or throws an exception if it cannot be renamed.
  private val prepareRename =
    (
        textDocument: TextDocument,
        position: Position,
        cancellationToken: CancellationToken
    ) =>
      this.optionalParser match
        case Some(parser) => tokenToRename(parser, position).vscRange
        case None => throw new Exception("The file has not been parsed yet")

  val BAMLRenameProvider =
    val provider = RenameProvider(provideRenameEdits)
    provider.setPrepareRename(prepareRename)
    provider

end BAMLLanguageFeatures
