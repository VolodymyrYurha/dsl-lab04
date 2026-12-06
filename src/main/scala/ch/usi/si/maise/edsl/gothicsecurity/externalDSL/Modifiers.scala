package ch.usi.si.maise.edsl.gothicsecurity.externalDSL

// The Token class is now in the common package, since it is shared with the
// BAML DSL.

sealed trait Modifier
case object RESET extends Modifier
case object INITIAL extends Modifier
