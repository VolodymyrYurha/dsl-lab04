import facades.vscode.mod.window
import facades.vscode.mod.ExtensionContext
import facades.vscode.mod.commands._
import facades.vscode.mod.languages._
import facades.vscode.mod.DocumentSelector
import facades.vscode.mod.DocumentFilter
import ch.usi.si.maise.edsl.gothicsecurity.language.LanguageFeatures._

import scala.scalajs.js
import scala.scalajs.js.annotation.JSExportTopLevel
import ch.usi.si.maise.edsl.gothicsecurity.language.LanguageFeatures
import ch.usi.si.maise.edsl.baml.language.BAMLLanguageFeatures
import facades.vscode.anon.Dispose
import facades.vscode.mod.workspace
import facades.vscode.mod.TextDocumentChangeEvent

object extension:

  @JSExportTopLevel("activate")
  def activate(context: ExtensionContext): Unit = 

    context.subscriptions.push(
      LanguageFeatures.diagnostics.asInstanceOf[Dispose]
    );

    if (window.activeTextEditor.isDefined && window.activeTextEditor.get.document.languageId == "gothic") then
      LanguageFeatures.parseAndRefreshDiagnostics(
        window.activeTextEditor.get.document
      )
    end if

    window.onDidChangeActiveTextEditor(editor =>
        if (editor.isDefined && editor.get.document.languageId == "gothic") then
        LanguageFeatures.parseAndRefreshDiagnostics(editor.get.document),
      null,
      null
    )

    workspace.onDidChangeTextDocument(
      (e: TextDocumentChangeEvent) => 
        // check that the document is of type gothic
        if (e.document.uri.scheme == "file" && 
          e.document.languageId == "gothic") then
            LanguageFeatures.parseAndRefreshDiagnostics(e.document)
      , null, null
    )

    val gothicDocumentSelector: DocumentSelector =
      DocumentFilter().setScheme("file").setLanguage("gothic")

    registerDocumentSymbolProvider(gothicDocumentSelector,
    LanguageFeatures.GothicDocumentSymbolProvider)

    registerCommand(command = "gothic.runAssertion",
      callback = LanguageFeatures.runAssertion)

    registerCodeLensProvider(gothicDocumentSelector,
      LanguageFeatures.AssertionsCodeLensProvider)

    registerDefinitionProvider(gothicDocumentSelector,
      LanguageFeatures.GothicDefinitionProvider)

    // ASSIGNMENT 04B: BAML language features

    context.subscriptions.push(
      BAMLLanguageFeatures.diagnostics.asInstanceOf[Dispose]
    );

    if (window.activeTextEditor.isDefined && window.activeTextEditor.get.document.languageId == "baml") then
      BAMLLanguageFeatures.parseAndRefreshDiagnostics(
        window.activeTextEditor.get.document
      )
    end if

    window.onDidChangeActiveTextEditor(editor =>
        if (editor.isDefined && editor.get.document.languageId == "baml") then
        BAMLLanguageFeatures.parseAndRefreshDiagnostics(editor.get.document),
      null,
      null
    )

    workspace.onDidChangeTextDocument(
      (e: TextDocumentChangeEvent) => 
        // check that the document is of type baml
        if (e.document.uri.scheme == "file" && 
          e.document.languageId == "baml") then
            BAMLLanguageFeatures.parseAndRefreshDiagnostics(e.document)
      , null, null
    )

    // Use this selector to register the providers of the BAML language
    // features.
    val bamlDocumentSelector: DocumentSelector =
      DocumentFilter().setScheme("file").setLanguage("baml")

    registerDocumentSymbolProvider(bamlDocumentSelector,
      BAMLLanguageFeatures.BAMLDocumentSymbolProvider)

    registerDefinitionProvider(bamlDocumentSelector,
      BAMLLanguageFeatures.BAMLDefinitionProvider)

    registerReferenceProvider(bamlDocumentSelector,
      BAMLLanguageFeatures.BAMLReferenceProvider)

    registerRenameProvider(bamlDocumentSelector,
      BAMLLanguageFeatures.BAMLRenameProvider)

    ()
  end activate

end extension
