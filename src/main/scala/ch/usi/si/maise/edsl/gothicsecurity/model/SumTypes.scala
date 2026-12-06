package ch.usi.si.maise.edsl.gothicsecurity.model

/** A generic named object in the state machine.
  *
  * It's either an abstract event or a state.
  */
sealed trait MachineObject:
  val name: Name

/** A state on the state machine.
  *
  * @param name
  *   The name of the state.
  * @param actions
  *   The set of commands sent by this state to the environment. Empty by
  *   default.
  */
case class State(
    val name: Name,
    val actions: Set[Command] = Set()
) extends MachineObject

/** An abstract event in the state machine.
  *
  * It's either an event or a command.
  */
sealed trait AbstractEvent extends MachineObject:
  /** The code of the abstract event.
    */
  val code: Code

/** Named environment event that triggers a transition.
  */
case class Event(val name: Name, val code: Code) extends AbstractEvent

/** This is a named command that can be sent to the environment by states.
  */
case class Command(val name: Name, val code: Code) extends AbstractEvent
