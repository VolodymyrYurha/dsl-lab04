package ch.usi.si.maise.edsl.gothicsecurity.externalDSL


import ch.usi.si.maise.edsl.gothicsecurity.model.*
import ch.usi.si.maise.edsl.common.Token
import facades.vscode.mod.Diagnostic
import facades.vscode.mod.DiagnosticSeverity
import scala.util.Try
import facades.vscode.mod.DocumentSymbol

import ch.usi.si.maise.edsl.common.DeclarationBlockSymbol

/** A symbol table for the Gothic Security DSL.
  *
  * Manages declared states, events, commands, the initial state, and the full
  * state machine.
  */
private case class SymbolTable(
    private val nameToObject: Map[Name, MachineObject] = Map(),
    val initialState: Option[State] = None,
    val resetEvents: Set[Event] = Set(),
    val symbols: List[DocumentSymbol] = List(),
    // the list of diagnostics.
    val diagnostics: List[Diagnostic] = List(),
    // this will contain the assertion and the
    // token corresponding to the assert keyword.
    // Why can't you implement it with a map?
    val assertions: List[(Token[String], Assertion)] = List(),
    // map from the name of an identifier to
    // the positioned token that corresponds to its
    // declaration.
    val nameToDefinition: Map[Name, Token[Name]] = Map(),
    val stateMachine: Option[StateMachine] = None
):

  private def buildDiagnostic[T](
      objectType: String,
      token: Token[T],
      message: String,
      severity: DiagnosticSeverity = DiagnosticSeverity.Error
  ): Diagnostic =
    val range = token.vscRange;
    Diagnostic(range, message, severity);

  private def undefinedObject(
      objectType: String,
      token: Token[Name]
  ): Diagnostic = buildDiagnostic(
    objectType,
    token,
    s"${objectType} name ${token.elem.value} has not been defined"
  )

  private def wrongObject(objectType: String, token: Token[Name]): Diagnostic =
    buildDiagnostic(
      objectType,
      token,
      s"Name ${token.elem.value} is not a ${objectType}"
    )

  private def alreadyDefinedObject(token: Token[Name]): Diagnostic =
    buildDiagnostic(
      "",
      token,
      s"name ${token.elem.value} has been already declared as ${nameToObject(token.elem)}"
    )

  private def alreadyDefinitedInitialState(token: Token[Name]): Diagnostic =
    buildDiagnostic(
      "",
      token,
      s"Initial state already defined as ${this.initialState.get}"
    )

  private def undefinedInitialState(token: Token[String]): Diagnostic =
    buildDiagnostic(
      "",
      token,
      s"No initial state defined"
    )

  def declareStateMachine(declarationToken: Token[String], transitions: Set[Transition]): SymbolTable = 
    val optionalInitialState = this.initialState
    optionalInitialState match
      case None =>
        val newDiagnostic = undefinedInitialState(declarationToken)
        this.copy(diagnostics = newDiagnostic :: this.diagnostics)
      case Some(initialState) =>
        this.copy(stateMachine = Some(StateMachine(initialState, transitions, resetEvents)))

  /** Resolves a name as a stateor fails if the name is undefined or has been
    * declared as something which is not a State.
    *
    * @param name
    *   the name of a previously declared state.
    */
  def resolveState(name: Token[Name]): Try[State] =
    Try:
      if (!nameToObject.contains(name.elem))
        throw new Exception(
          s"state name ${name.elem.value} has not been defined"
        )
      nameToObject(name.elem) match
        case s: State => s
        case _ =>
          throw new Exception(
            s"Name ${name.elem.value} has not been declared as a state"
          )

  /** Resolves a name as an event, or fails if the name is undefined or has been
    * declared as something which is not an Event.
    *
    * @param name
    *   the name of an event.
    */
  def resolveEvent(nameToken: Token[Name]): Try[Event] = Try:
    val name = nameToken.elem
    if (!nameToObject.contains(name))
      throw new Exception(s"event name ${name.value} has not been defined")
    nameToObject(name) match
      case e: Event => e
      case _ =>
        throw new Exception(
          s"name ${name.value} has not been declared as an event"
        )

  /** Resolves a name as a command, or fails if the name is undefined or has
    * been declared as something which is not a Command.
    *
    * @param name
    *   the name of a command.
    */
  def resolveCommand(name: Name): Try[Command] = Try:
    if (!nameToObject.contains(name)) then
      throw new Exception(s"command name ${name.value} has not been defined")
    nameToObject(name) match
      case c: Command => c
      case _ =>
        throw new Exception(
          s"name ${name.value} has not been declared as a command"
        )

  /** Returns true if the a given name has been already declared as a state.
    */
  def containsState(name: Name): Boolean = nameToObject.contains(name) &&
    nameToObject(name).isInstanceOf[State]

  /** Returns true if the a given name has been already declared as an event.
    */
  def containsEvent(name: Name): Boolean = nameToObject.contains(name) &&
    nameToObject(name).isInstanceOf[Event]

  /** Returns true if the a given name has been already declared as an event.
    */
  def containsCommand(name: Name): Boolean = nameToObject.contains(name) &&
    nameToObject(name).isInstanceOf[Command]

  def ensureNameIsState(name: Token[Name]): SymbolTable =
    if (!nameToObject.contains(name.elem)) then
      this.copy(diagnostics = undefinedObject("state", name) :: diagnostics)
    else
      nameToObject(name.elem) match
        case _: State => this
        case _ =>
          this.copy(diagnostics = wrongObject("state", name) :: diagnostics)
    end if
  end ensureNameIsState

  def ensureNameIsEvent(identifier: Token[Name]): SymbolTable =
    if (!nameToObject.contains(identifier.elem)) then
      val error = undefinedObject("event", identifier)
      this.copy(diagnostics = error :: diagnostics)
    else
      nameToObject(identifier.elem) match
        case e: Event => this
        case _ =>
          val error = wrongObject("event", identifier)
          this.copy(diagnostics = error :: diagnostics)
  end ensureNameIsEvent

  def ensureNameIsCommand(name: Token[Name]): SymbolTable =
    if (!nameToObject.contains(name.elem)) then
      this.copy(diagnostics = undefinedObject("command", name) :: diagnostics)
    else
      nameToObject(name.elem) match
        case _: Command => this
        case _ =>
          this.copy(diagnostics = wrongObject("command", name) :: diagnostics)
    end if
  end ensureNameIsCommand

  /** Adds a declared state to the table.
    */
  def addState(
      identifier: Token[Name],
      state: State,
      isInitial: Boolean = false
  ): SymbolTable =
    if (nameToObject.contains(identifier.elem)) then
      this.copy(diagnostics = alreadyDefinedObject(identifier) :: diagnostics)
    else if (initialState.isDefined && isInitial)
      this.copy(diagnostics =
        alreadyDefinitedInitialState(identifier) :: diagnostics
      )
    else
      this.copy(
        nameToObject = nameToObject + (identifier.elem -> state),
        // this will add a key-value pair to the nameToDefinition map.
        nameToDefinition = nameToDefinition + (identifier.elem -> identifier),
        initialState = if (isInitial) Some(state) else initialState
      )
  end addState

  /** Adds a declared event to the table.
    */
  def addAbstractEvent(
      identifier: Token[Name],
      event: AbstractEvent
  ): SymbolTable =
    if (nameToObject.contains(identifier.elem)) then
      this.copy(diagnostics = alreadyDefinedObject(identifier) :: diagnostics)
    else
      this.copy(
        nameToObject = nameToObject + (identifier.elem -> event),
        nameToDefinition = nameToDefinition + (identifier.elem -> identifier)
      )
  end addAbstractEvent

  def addEvent(name: Token[Name], event: Event, isReset: Boolean): SymbolTable = 
    val symbolTable = this.addAbstractEvent(name, event)
    if isReset then 
        symbolTable.copy(resetEvents = symbolTable.resetEvents + event)
    else
        symbolTable 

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
  end addDeclarationBlock

  val hasErrors = this.diagnostics.nonEmpty

  def addAssertion(
      startingToken: Token[String],
      assertion: Assertion
  ): SymbolTable =
    this.copy(assertions = (startingToken, assertion) :: assertions)
