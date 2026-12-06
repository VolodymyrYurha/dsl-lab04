package ch.usi.si.maise.edsl.common

import facades.vscode.mod.{Range => VRange}
import facades.vscode.mod.DocumentSymbol
import facades.vscode.mod.SymbolKind
import facades.vscode.mod.{Position => VPosition}

import org.parboiled2.Position

/** Models a generic token with position, shared by all the DSLs of this
  * project.
  *
  * A token has a representation (a string), and its solution model type T. For
  * example, some tokens may represent identifiers, having a Name, or a literal
  * (a string value, a number, a code).
  *
  * The type parameter is covariant: a Token[BAMLStringValue] is also a
  * Token[BAMLValue], and any token is a Token[Any].
  */
case class Token[+T](val pos: Position, val rep: String, val elem: T):
  // VRange and VPosition are part of the vscode API. In vscode, positions are
  // 0-based, while in the combinator library they start from 1 as the first
  // row/column.

  // The lines of the representation: most tokens are on a single line, but
  // some (e.g., block strings) can span more lines.
  private lazy val repLines = rep.split("\n", -1)

  // The starting position of the token.
  lazy val vscPos = VPosition(pos.line - 1, pos.column - 1)

  // The position right after the last character of the token.
  lazy val vscEndPos =
    if repLines.length == 1 then
      VPosition(pos.line - 1, pos.column - 1 + rep.length)
    else VPosition(pos.line - 1 + repLines.length - 1, repLines.last.length)

  // This is the range of the token - i.e., a pair of positions, the starting
  // position and the ending position of the token.
  lazy val vscRange = VRange(vscPos, vscEndPos)

  def map[B](fun: T => B) =
    Token(pos, rep, fun(elem))

  def asSymbol(kind: SymbolKind): DocumentSymbol =
    DocumentSymbol(rep, rep, kind, vscRange, vscRange)
end Token
