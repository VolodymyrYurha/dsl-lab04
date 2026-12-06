package ch.usi.si.maise.edsl.common

import facades.vscode.mod.DocumentSymbol
import facades.vscode.mod.SymbolKind
import facades.vscode.mod.{Range => VRange}
import scala.scalajs.js.JSConverters._

/** Represent block symbols, i.e. declaration blocks, in a DSL. This trait
  * defines a method to retrieve the document symbol containing the children
  * for these blocks.
  */
trait DeclarationBlockSymbol:
  def asVSCDocumentSymbol: DocumentSymbol

/** This is a block declaration for entities, like state/event/command
  * declarations in the Gothic Security DSL.
  *
  * The children are tokens of any type (tokens are covariant, so any token is
  * a Token[Any]): only their representation and their position are used.
  */
case class EntityDeclarationBlockSymbol(
    keyword: Token[String],
    children: List[Token[Any]],
    fullRange: VRange
) extends DeclarationBlockSymbol:

  def asVSCDocumentSymbol =
    // first create the symbol
    val symbol = DocumentSymbol(
      keyword.rep,
      s"${keyword.rep} declarations",
      SymbolKind.Enum,
      fullRange,
      keyword.vscRange
    )
    symbol.children = children
      .map: child =>
        child.asSymbol(SymbolKind.Field)
      .toJSArray
    symbol

end EntityDeclarationBlockSymbol
