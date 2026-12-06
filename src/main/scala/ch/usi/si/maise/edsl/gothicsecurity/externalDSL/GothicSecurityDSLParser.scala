package ch.usi.si.maise.edsl.gothicsecurity.externalDSL

import org.parboiled2.*
import ch.usi.si.maise.edsl.common.Token
import ch.usi.si.maise.edsl.gothicsecurity.model.StateMachine
import ch.usi.si.maise.edsl.gothicsecurity.model.Command
import ch.usi.si.maise.edsl.gothicsecurity.model.Name
import ch.usi.si.maise.edsl.gothicsecurity.model.Code
import ch.usi.si.maise.edsl.gothicsecurity.model.Event
import ch.usi.si.maise.edsl.gothicsecurity.model.State
import ch.usi.si.maise.edsl.gothicsecurity.model.Transition
import scala.util.Try
import ch.usi.si.maise.edsl.gothicsecurity.model.Trace
import ch.usi.si.maise.edsl.gothicsecurity.model.Assertion

import facades.vscode.mod.{ Range => VRange }
import ch.usi.si.maise.edsl.common.EntityDeclarationBlockSymbol

/** Trait to declare grammar rules for the Gothic Security DSL. It extends the
  * trait that declares tokens, so that the corresponding methods are available
  * and can be used. This version has full semantic actions, leveraging a symbol
  * table and
  */
trait GothicSecurityDSLRules extends GothicSecurityDSLTokens:

  /** Ignore this for now, but it allows to automatically turn a Failure in a
    * Try into a parser failure, otherwise returning the value in Success.
    */
  extension [T](t: Try[T])
    inline def getOrFailParser = rule:
      (test(t.isSuccess) ~ push(t.get)) | failX("Failure to Ignore")

  /** A symbol table to keep track of the declared symbols and retrieve them
    * when needed.
    */
  private var _symbolTable = SymbolTable()

  def symbolTable: SymbolTable = this._symbolTable

  /** This rule parses some initial space and resets the symbol table. There are
    * cases where if the parser encounters a failure, it may restart parsing the
    * rules and thus re-run through declarations, generating spurious errors. In
    * this case, we reset the symbol table if the parser tries to re-parse the
    * state machine declaration.
    */
  def InitialSpace: Rule0 = rule:
    WSS ~> (() => this._symbolTable = SymbolTable())

  /** Top rule: a state machine DSL is a state machine declaration plus some
    * assertions.
    */
  def StateMachineDSL: Rule1[StateMachine] = rule:
    InitialSpace ~ StateMachineDeclaration ~ AssertionStatements ~ EOI

  /** A state machine declaration is a sequence of command, state, event, and
    * transition declarations, wrapped on braces. The rule also saves the
    * declared state machine on the symbol table, and fails the parser if no
    * initial state has been declared.
    */
  def StateMachineDeclaration: Rule1[StateMachine] = rule:
    `statemachine` ~ `{` ~
      CommandsDeclaration ~
      StatesDeclaration ~
      EventsDeclaration ~
      TransitionsDeclaration ~ `}` ~> (
        (
            keyword: Token[String],
            _,
            commands: Seq[Command],
            states: Seq[State],
            events: Seq[Event],
            transitions: Seq[Transition],
            closingBrace: Token[String]
        ) =>
          this._symbolTable = this._symbolTable.declareStateMachine(keyword, transitions.toSet)
          this._symbolTable.stateMachine.get
      )

  /** Commands Declaration Block. It's introduced by a `commands` keyword, it's
    * delimited by braces, and it's composed of a list of command declarations
    * separated by commas.
    *
    * Since the only Rule1[T] is a CommandDeclaration, and it is used in the
    * context of a oneOrMore combinator, the rule pushes a Seq[Command] in the
    * value stack.
    */
  def CommandsDeclaration: Rule1[Seq[Command]] = rule:
    `commands` ~ `{` ~ oneOrMore(CommandDeclaration).separatedBy(`,`) ~ `}` ~>
      ((commandsKeyword, _, commands, endingBrace) => 
        val children = commands.toList.map:
          event => this.symbolTable.nameToDefinition(event.name)
        val fullRange = VRange(commandsKeyword.vscRange.start, endingBrace.vscRange.end)
        val declarationBlock = EntityDeclarationBlockSymbol(commandsKeyword, children, fullRange)
        this._symbolTable = this._symbolTable.addDeclarationBlock(declarationBlock)  
        commands)

  /** Single command declaration with code literal.
    *
    * The rule also saves the command in the symbol table for future use. Errors
    * are generated if a command has been declared with the same name already.
    */
  def CommandDeclaration: Rule1[Command] = rule:
    Identifier ~ `with` ~ `code` ~ CodeLiteral ~> (
      (commandToken: Token[Name], _, _, codeToken: Token[Code]) =>
        val commandName = commandToken.elem
        val newCommand = Command(commandName, codeToken.elem)
        this._symbolTable =
          this._symbolTable.addAbstractEvent(commandToken, newCommand)
        newCommand
    )

  /** States declaration block. The block is introduced by a `states` keyword,
    * it's delimited by braces, and it's composed by one or more state
    * declarations separated by a comma.
    *
    * Pushes a Seq of States in the value stack.
    */
  def StatesDeclaration: Rule1[Seq[State]] = rule:
    `states` ~ `{` ~ oneOrMore(StateDeclaration).separatedBy(`,`) ~ `}` ~>
      ((statesKeyword, _, states, endingBrace) => 
        val children = states.toList.map:
          event => this.symbolTable.nameToDefinition(event.name)
        val fullRange = VRange(statesKeyword.vscRange.start, endingBrace.vscRange.end)
        val declarationBlock = EntityDeclarationBlockSymbol(statesKeyword, children, fullRange)
        this._symbolTable = this._symbolTable.addDeclarationBlock(declarationBlock)
        states)

  /*
   * Single state declaration.
   * It's introduced by an optional initial flag (to mark the initial state),
   * an identifier for the name of the state, and optionally a list of actions
   * activated in the state.
   *
   */
  def StateDeclaration: Rule1[State] = rule:
    (`initial`).? ~ Identifier ~
      (ActionList).? ~> (
        (
            optionalInitial: Option[Token[INITIAL.type]],
            stateName: Token[Name],
            actions: Option[Seq[Command]] // Set[Command]
        ) =>
          val actionsSet = actions.getOrElse(Seq()).toSet
          val newState = State(stateName.elem, actionsSet)
          this._symbolTable = this._symbolTable.addState(
            stateName,
            newState,
            optionalInitial.isDefined
          )
          newState
      )

  /** An action list.
    */
  def ActionList: Rule1[Seq[Command]] = rule:
    `with` ~ `actions` ~ `(` ~ oneOrMore(CommandReference).separatedBy(
      `,`
    ) ~ `)` ~>
      ((_, _, _, commandReferences, _) => commandReferences)

  /** A command reference, to be used in an action list. It's a reference to a
    * previously declared action/command, and it is retrieved from the symbol
    * table.
    */
  def CommandReference: Rule1[Command] = rule:
    Identifier ~> ((commandName: Token[Name]) =>
      this._symbolTable = this.symbolTable.ensureNameIsCommand(commandName)
      this._symbolTable.resolveCommand(commandName.elem).getOrFailParser
    )

  /** * A block to declare events. It's introduced by the events keyword,
    * delimited by braces, and composed of a list of event declarations
    * separated by a comma.
    *
    * Produces a List of Events.
    */
  def EventsDeclaration: Rule1[Seq[Event]] = rule:
    `events` ~ `{` ~ oneOrMore(EventDeclaration).separatedBy(`,`) ~ `}` ~>
      ((eventsKeyword, _, events, endingBrace) => 
        val children = events.toList.map:
          event => this.symbolTable.nameToDefinition(event.name)
        val fullRange = VRange(eventsKeyword.vscRange.start, endingBrace.vscRange.end)
        val declarationBlock = EntityDeclarationBlockSymbol(eventsKeyword, children, fullRange)
        this._symbolTable = this._symbolTable.addDeclarationBlock(declarationBlock)
        events
      )

    /*
     * An event declaration with its code.
     *
     * Produces an Event, and saves it in the symbol table.
     */
  def EventDeclaration: Rule1[Event] = rule:
    optional(`reset`) ~ Identifier ~ `with` ~ `code` ~ CodeLiteral ~> (
      (optionalReset: Option[Token[RESET.type]], eventNameToken: Token[Name], _, _, codeToken: Token[Code]) =>
        val eventName = eventNameToken.elem
        val code = codeToken.elem
        val newEvent = Event(eventName, code)
        this._symbolTable = this._symbolTable.addEvent(
          eventNameToken,
          newEvent,
          optionalReset.isDefined
        )
        newEvent
    )

  /** A reference to a previously declared state as resolved from the symbol
    * table.
    */
  def StateReference: Rule1[State] = rule:
    Identifier ~> ((stateName: Token[Name]) =>
      this._symbolTable = this._symbolTable.ensureNameIsState(stateName)
      this._symbolTable.resolveState(stateName).getOrFailParser
    )

  /** A reference to a previously declared event as resolved from the symbol
    * table.
    */
  def EventReference: Rule1[Event] = rule:
    Identifier ~> ((eventName: Token[Name]) =>
      this._symbolTable = this._symbolTable.ensureNameIsEvent(eventName)
      this._symbolTable.resolveEvent(eventName).getOrFailParser
    )

  /** A sequence of transitions declarations, each one from a given source
    * state. Since the state machine requires only a sequence of transitions, we
    * flatten the list.
    */
  def TransitionsDeclaration: Rule1[Seq[Transition]] = rule:
    oneOrMore(TransitionsBySourceStateDeclaration) ~> (
      (transitionsOfTransitions: Seq[Seq[Transition]]) =>
        transitionsOfTransitions.flatten
    )

  /** A helper class to hold a trigger event and a target state.
    */
  private case class EventToTargetStatePair(
      event: Event,
      targetState: State
  )

  /** A single transition declaration for the same source state (as context).
    *
    * The implementation uses a map on a sequence.
    *
    * Given a function f: A -> B and a seq l1 = Seq[A](a1, a2, a3, ..., an)
    *
    * l1.map(f) = Seq(f(a1), f(a2), f(a3), ..., f(an)), of type Seq[B].
    *
    * In our case, we want to produce a Seq[Transition] from a
    * Seq[PartialTransition], so the function passed to the lambda constructs a
    * complete transition by using the parsed source state, and the trigget and
    * target state coming from each partial transition.
    *
    * Think about a possible extension: how would you change the parser and/or
    * the symbol table to generate an error if a transition is re-declared?
    */
  def TransitionsBySourceStateDeclaration: Rule1[Seq[Transition]] = rule:
    `transitions` ~ `from` ~ StateReference ~ `{` ~
      oneOrMore(TriggerToTargetStateDeclaration) ~
      `}` ~> (
        (
            _,
            _,
            sourceState: State,
            _,
            eventToTargetStatePairs: Seq[EventToTargetStatePair],
            closingBrace: Token[String]
        ) =>
          eventToTargetStatePairs.map: eventToTargetStatePair =>
            Transition(
              sourceState,
              eventToTargetStatePair.event,
              eventToTargetStatePair.targetState
            )
      )

  /*
   * A partial transition declaration, implicitly from a sourceState
   * declared before, and containing a single event and
   * (target) state reference.
   *
   * It produces an intermediate object that is used only for parsing
   * - EventToTargetStatePair - that is not part of the semantic model.
   */
  private def TriggerToTargetStateDeclaration: Rule1[EventToTargetStatePair] =
    rule:
      EventReference ~ `->` ~ StateReference ~ `;` ~> (
        (event: Event, _, targetState: State, _) =>
          EventToTargetStatePair(
            event,
            targetState
          )
      )

  /* Rules for Assertions */

  /** Zero or more assertions.
    */
  def AssertionStatements: Rule0 = rule:
    zeroOrMore(AssertionStatement)

  /** A trace reference, i.e., a sequence of event references separated by
    * commas.
    */
  def TraceReference: Rule1[Trace] = rule:
    oneOrMore(EventReference).separatedBy(`,`) ~> ((eventSeq: Seq[Event]) =>
      Trace(eventSeq.toList)
    )

  /** An assertion that gets interpreted right after parsing.
    *
    * The state machine to execute the assertion is taken from the symbol table;
    * in our case, the absence of the state machine is essentially impossible,
    * since the parser need to succeed to parse an assertion - but the compiler
    * doesn't know it, so we need to add the 'case None' in the match
    * expression.
    *
    * Otherwise, we construct and execute the assertion.
    */
  def AssertionStatement: Rule0 = rule:
    `assert` ~ TraceReference ~ `equals` ~ StateReference ~ `;` ~> (
      (assertKeyword: Token[String], trace: Trace, _, targetState: State, _) =>
        val tryStateMachine: Try[StateMachine] = Try:
          this._symbolTable.stateMachine match
            case None =>
              throw IllegalStateException("No state machine declared")
            case Some(stateMachine) => stateMachine

        tryStateMachine.foreach: stateMachine =>
          val assertion = Assertion(stateMachine, trace, targetState)
          this._symbolTable = this.symbolTable.addAssertion(assertKeyword, assertion)
    )

end GothicSecurityDSLRules

/** The actual parser, which simply implements the constructor taking a parser
  * input (i.e., a string).
  */
case class GothicSecurityDSLParser(val input: ParserInput)
    extends GothicSecurityDSLRules
