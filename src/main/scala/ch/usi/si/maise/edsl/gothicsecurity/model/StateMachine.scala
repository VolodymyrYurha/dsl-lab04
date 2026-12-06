package ch.usi.si.maise.edsl.gothicsecurity.model

/** A state machine.
  *
  * Note: the reset events have no semantics in this specific implementation.
  * You can add it in a few ways: for example, you can force certain transitions
  * involving reset events to be present in the transition sets.
  *
  * @param initialState
  *   the initial state of the machine.
  * @param a
  *   set of transitions. Must be non-empty.
  * @param a
  *   set of reset events. Empty by default.
  */
case class StateMachine(
    val initialState: State,
    val transitions: Set[Transition],
    val resetEvents: Set[Event] = Set()
):
  require(transitions.size > 0)

  private val allTransitions = transitions ++ states.flatMap: state =>
    resetEvents.map: resetEvent =>
      Transition(state, resetEvent, initialState)

    /** The set of states of the machine.
    *
    * The state is the set of all the distinct source and target states
    * appearing in the transitions.
    */
  def states: Set[State] = transitions
    .flatMap: transition =>
      Set(transition.source, transition.target)
    .toSet

  /** The set of possible events in the machine.
    */
  def events: Set[Event] = allTransitions
    .map: transition =>
      transition.trigger
    .toSet

  /** Returns the outgoing transitions from a given state.
    *
    * @param from
    *   a state in the machine.
    */
  def transitionsFrom(from: State): Set[Transition] =
    stateToOutgoingTransitions(from)

  /*
   * An internal map that stores the outgoing transitions for each state.
   */
  private lazy val stateToOutgoingTransitions: Map[State, Set[Transition]] =
    allTransitions.groupBy(_.source)

  /** Constructs a new state machine by adding a new transition.
    *
    * @param newTransition
    *   the transition to be added
    */
  def addTransition(newTransition: Transition) =
    StateMachine(initialState, transitions + newTransition, resetEvents)

  /** Given a source state and an event, computes the next state as specified
    * in the machine.
    *
    * @param source
    *   a source state.
    * @param event
    *   an event.
    *
    * @return
    *   either the reached state or None if the transition is not possible.
    */
  def delta(source: State, event: Event): Option[State] =
    transitionsFrom(source)
        // finds the transition in the machine, and check if the guard is active.
        .find(ev => ev.trigger == event)
        // computes the effects of the transitions, and returns the target
        .map: (transition: Transition) =>
          transition.target

  /** Given a starting state, and a trace, computes the state reached after the
    * trace.
    */
  def delta(source: State, trace: Trace): Option[State] =
    val optionalSourceState: Option[State] = Some(source)

    trace.events.foldLeft(optionalSourceState)(
      (current: Option[State], event: Event) =>
        current.flatMap: state =>
          delta(state, event)
    )
