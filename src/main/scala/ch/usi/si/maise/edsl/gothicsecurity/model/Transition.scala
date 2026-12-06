package ch.usi.si.maise.edsl.gothicsecurity.model

/** A transition in a state machine.
  *
  * @param source
  *   the source state.
  * @param trigger
  *   the event that triggers the transition.
  * @param target
  *   the target state.
  */
case class Transition(source: State, trigger: Event, target: State)
