package ch.usi.si.maise.edsl.baml.externalDSL

import ch.usi.si.maise.edsl.baml.model.*
import ch.usi.si.maise.edsl.common.Token
import ch.usi.si.maise.edsl.common.DeclarationBlockSymbol
import scala.util.Try

import facades.vscode.mod.Diagnostic
import facades.vscode.mod.DiagnosticSeverity
import facades.vscode.mod.DocumentSymbol

/** A symbol table for the BAML DSL.
  *
  * All declarations (classes, enums, clients, and functions) share the same
  * namespace.
  *
  * Types must be declared before being used: a class or enum is added to the
  * symbol table only once its declaration is complete, so it cannot refer to
  * itself or to types declared after it.
  *
  * Differently from the version of Assignment 02, redeclarations do not fail
  * the parser: they are reported as diagnostics, positioned on the token of
  * the redeclared name.
  *
  * @param nameToDeclaration
  *   a map from name to declarations.
  * @param currentDeclaration
  *   the class or enum being declared.
  * @param currentMembers
  *   the members of the class or enum being declared, in order.
  * @param bamlFile
  *   the constructed BAML file, available only if the parser succeeds.
  * @param diagnostics
  *   the list of diagnostics.
  * @param symbols
  *   the document symbols of the declarations, in reverse order.
  */
private case class SymbolTable(
    private val nameToDeclaration: Map[Name, BAMLDeclaration] = Map(),
    private val currentDeclaration: Option[CurrentDeclaration] = None,
    private val currentMembers: Seq[BAMLMember] = Seq(),
    val bamlFile: Option[BAMLFile] = None,
    val diagnostics: List[Diagnostic] = List(),
    val nameToDefinition: Map[Name, Token[Name]] = Map(),
    val references: List[Token[Name]] = List(),
    val symbols: List[DocumentSymbol] = List()
):

  // Helper methods to construct diagnostics

  private def buildDiagnostic[T](
      token: Token[T],
      message: String,
      severity: DiagnosticSeverity = DiagnosticSeverity.Error
  ): Diagnostic =
    val range = token.vscRange
    Diagnostic(range, message, severity)

  private def undefinedObject(
      objectType: String,
      token: Token[Name]
  ): Diagnostic = buildDiagnostic(
    token,
    s"${objectType} name ${token.elem.rep} has not been defined"
  )

  private def wrongObject(objectType: String, token: Token[Name]): Diagnostic =
    buildDiagnostic(
      token,
      s"Name ${token.elem.rep} is not a ${objectType}"
    )

  private def alreadyDeclared(token: Token[Name]): Diagnostic =
    buildDiagnostic(
      token,
      s"name ${token.elem.rep} has been already declared"
    )

  private def memberAlreadyDeclared(
      token: Token[Name],
      declaration: CurrentDeclaration
  ): Diagnostic =
    buildDiagnostic(
      token,
      s"member ${token.elem.rep} has been already declared in ${declaration.name.rep}"
    )

  /** Saves the BAML file constructed by the parser.
    */
  def declareFile(file: BAMLFile): SymbolTable =
    this.copy(bamlFile = Some(file))

  /** Adds a declaration (class, enum, client, or function) to the symbol table.
    *
    * If the name has been already declared, the declaration is not added, and
    * a diagnostic is produced.
    *
    * @param nameToken
    *   the token of the name of the declaration.
    * @param declaration
    *   the declaration to add.
    */
  def addDeclaration(
      nameToken: Token[Name],
      declaration: BAMLDeclaration
  ): SymbolTable =
    if (nameToDeclaration.contains(nameToken.elem)) then
      this.copy(diagnostics = alreadyDeclared(nameToken) :: diagnostics)
    else
      this.copy(
        nameToDeclaration = nameToDeclaration + (nameToken.elem -> declaration),
        nameToDefinition = nameToDefinition + (nameToken.elem -> nameToken)
      )

  def addReference(nameToken: Token[Name]): SymbolTable =
    this.copy(references = nameToken :: references)

  /** Adds a document symbol to the table.
    */
  def addSymbol(symbolInfo: DocumentSymbol): SymbolTable =
    this.copy(symbols = symbolInfo :: symbols)

  /** Adds a declaration block, a special symbol with children.
    */
  def addDeclarationBlock(
      declarationBlockSymbol: DeclarationBlockSymbol
  ): SymbolTable =
    this.addSymbol(declarationBlockSymbol.asVSCDocumentSymbol)

  def isTypeOrClient(name: Name): Boolean =
    resolveType(name).isSuccess || resolveClient(name).isSuccess

  def referencesTo(name: Name): List[Token[Name]] =
    references.filter(reference => reference.elem == name).reverse

  /** Resolves a name as a declared type, returning a class reference or an enum
    * reference depending on how the name has been declared.
    *
    * @param name
    *   the name of a previously declared class or enum.
    */
  def resolveType(name: Name): Try[BAMLTypeReference] =
    Try:
      if (!nameToDeclaration.contains(name))
        throw IllegalArgumentException(
          s"${ParserFailures.failureToIgnore}: Type named ${name.rep} has not been declared"
        )
      nameToDeclaration(name) match
        case c: BAMLClassDeclaration => BAMLClassReference(c.name)
        case e: BAMLEnumDeclaration  => BAMLEnumReference(e.name)
        case _ =>
          throw IllegalArgumentException(
            s"${ParserFailures.failureToIgnore}: Name ${name.rep} has not been declared as a type"
          )

  /** Resolves a name as a client or fails if the name is undefined or has been
    * declared as something which is not a client. It returns a client
    * reference, to be used in functions.
    *
    * @param name
    *   the name of a previously declared client.
    */
  def resolveClient(name: Name): Try[BAMLClientReference] =
    Try:
      if (!nameToDeclaration.contains(name))
        throw IllegalArgumentException(
          s"${ParserFailures.failureToIgnore}: client named ${name.rep} has not been declared"
        )
      nameToDeclaration(name) match
        case c: BAMLClientDeclaration => BAMLClientReference(c.name)
        case _ =>
          throw IllegalArgumentException(
            s"${ParserFailures.failureToIgnore}: Name ${name.rep} has not been declared as a client"
          )

  def ensureNameIsType(nameToken: Token[Name]): SymbolTable =
    if (!nameToDeclaration.contains(nameToken.elem)) then
      this.copy(diagnostics = undefinedObject("type", nameToken) :: diagnostics)
    else
      nameToDeclaration(nameToken.elem) match
        case _: BAMLClassDeclaration => this
        case _: BAMLEnumDeclaration  => this
        case _ =>
          this.copy(diagnostics = wrongObject("type", nameToken) :: diagnostics)
    end if
  end ensureNameIsType

  def ensureNameIsClient(nameToken: Token[Name]): SymbolTable =
    if (!nameToDeclaration.contains(nameToken.elem)) then
      this.copy(diagnostics =
        undefinedObject("client", nameToken) :: diagnostics
      )
    else
      nameToDeclaration(nameToken.elem) match
        case _: BAMLClientDeclaration => this
        case _ =>
          this.copy(diagnostics =
            wrongObject("client", nameToken) :: diagnostics
          )
    end if
  end ensureNameIsClient

  // Members of classes and enums

  /** Enters the declaration of a class with the given name.
    *
    * @param nameToken
    *   the token of the name of the class being declared.
    */
  def enterCurrentClass(nameToken: Token[Name]): SymbolTable =
    this.copy(
      currentDeclaration =
        Some(CurrentDeclaration.CurrentClass(nameToken.elem)),
      currentMembers = Seq()
    )

  /** Enters the declaration of an enum with the given name.
    *
    * @param nameToken
    *   the token of the name of the enum being declared.
    */
  def enterCurrentEnum(nameToken: Token[Name]): SymbolTable =
    this.copy(
      currentDeclaration = Some(CurrentDeclaration.CurrentEnum(nameToken.elem)),
      currentMembers = Seq()
    )

  /** Adds a member to the class or enum being declared.
    *
    * This methods ONLY modifies the symbol table, not the declaration - the
    * declaration will be constructed only by calling the exitCurrentClass() or
    * exitCurrentEnum() methods.
    *
    * If a member with the same name has been already added, the member is not
    * added, and a diagnostic is produced.
    *
    * @param nameToken
    *   the token of the name of the member.
    * @param member
    *   the member to add.
    */
  def addMemberToCurrentDeclaration(
      nameToken: Token[Name],
      member: BAMLMember
  ): SymbolTable =
    val declaration = this.currentDeclaration match
      case Some(declaration) => declaration
      case None =>
        throw IllegalStateException(
          "Fatal error: no current declaration, cannot add member."
        )

    (declaration, member) match
      case (CurrentDeclaration.CurrentClass(_), _: BAMLClassField) => ()
      case (CurrentDeclaration.CurrentEnum(_), _: BAMLEnumValue)   => ()
      case _ =>
        throw IllegalArgumentException(
          s"Fatal error: cannot add member ${member.name.rep} to ${declaration.name.rep}: fields belong to classes, values to enums."
        )

    if (currentMembers.exists { _.name == member.name }) then
      this.copy(diagnostics =
        memberAlreadyDeclared(nameToken, declaration) :: diagnostics
      )
    else this.copy(currentMembers = currentMembers :+ member)

  /** Exits the declaration of the current class, returning it complete with all
    * its fields, in the order in which they have been added.
    */
  def exitCurrentClass(): BAMLClassDeclaration =
    this.currentDeclaration match
      case Some(CurrentDeclaration.CurrentClass(name)) =>
        BAMLClassDeclaration(
          name,
          currentMembers.collect:
            case field: BAMLClassField => field
        )
      case _ =>
        throw IllegalStateException(
          "Fatal error: cannot exit a class before entering it."
        )

  /** Exits the declaration of the current enum, returning it complete with all
    * its values, in the order in which they have been added.
    */
  def exitCurrentEnum(): BAMLEnumDeclaration =
    this.currentDeclaration match
      case Some(CurrentDeclaration.CurrentEnum(name)) =>
        BAMLEnumDeclaration(
          name,
          currentMembers.collect:
            case value: BAMLEnumValue => value
        )
      case _ =>
        throw IllegalStateException(
          "Fatal error: cannot exit an enum before entering it."
        )

/** The class or enum currently being declared.
  */
private enum CurrentDeclaration(val name: Name):
  case CurrentClass(className: Name) extends CurrentDeclaration(className)
  case CurrentEnum(enumName: Name) extends CurrentDeclaration(enumName)

object ParserFailures:
  val failureToIgnore = "Failure to Ignore"
