package ch.usi.si.maise.edsl.gothicsecurity.model

/** Represents a name for state machine object.
  *
  * @param value
  *   the string value for the name. Must not be empty.
  */
case class Name(val value: String):
  require(value != null && value.length > 0)

  /** A code.
    *
    * @param value
    *   the string value for the code. Must be exactly of 4 characters.
    */
case class Code(val value: String):
  require(value != null && value.length == 4)
