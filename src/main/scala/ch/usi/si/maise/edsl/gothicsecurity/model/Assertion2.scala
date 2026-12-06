package ch.usi.si.maise.edsl.gothicsecurity.model

import scala.util.Try

/** A trace is a sequence of events.
  *
  * @param events
  *   A sequence of events
  */
case class Trace(events: List[Event]):
  override def toString = events
    .map: event =>
      event.name.value
    .mkString("trace(", ", ", ")")

/** Represents an assertion for a state machine.
  *
  * @param stateMachine
  *   the state machine on which to check the assertion.
  * @param trace
  *   a trace.
  * @param target
  *   the target state that should be reached after the trace.
  */
case class Assertion(stateMachine: StateMachine, trace: Trace, target: State):

  /** Executes the assertion.
    *
    * @return
    *   success iff the assertion is valid. If the computation ends with a
    *   failure, the exception contains the detailed message, i.e. either if the
    *   trace is 'unreachable', or the reached state is different from the
    *   target state in the assertion.
    */
  def execute(): Try[Boolean] = Try:
    // delta: State x Event -> Option[State] where None means unreachable
    // delta*: State x Event* -> Option[State]
    // delta(delta(delta(s,e1),e2),e3...) where e1,e2,e3 is an Event* (Trace)
    val traceResult = stateMachine.delta(stateMachine.initialState, trace)

    traceResult match
      case Some(someState) if someState == target => true
      case None => throw new Exception(s"Trace ${trace} is unreachable")
      case Some(someOtherState) =>
        throw new Exception(
          s"Trace ${trace} leads to ${someOtherState.name}, not ${target.name}"
        )

  override def toString = s"${trace} equals ${target.name.value}"
