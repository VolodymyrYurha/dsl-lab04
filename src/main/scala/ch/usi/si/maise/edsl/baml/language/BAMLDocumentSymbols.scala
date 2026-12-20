package ch.usi.si.maise.edsl.baml.language

import ch.usi.si.maise.edsl.common.Token
import ch.usi.si.maise.edsl.common.DeclarationBlockSymbol
import ch.usi.si.maise.edsl.baml.model.Name
import facades.vscode.mod.DocumentSymbol
import facades.vscode.mod.SymbolKind
import facades.vscode.mod.{Range => VRange}
import scala.scalajs.js.JSConverters._

case class BAMLDeclarationBlockSymbol(
    keyword: Token[String],
    nameToken: Token[Name],
    kind: SymbolKind,
    children: List[Token[Any]],
    childrenKind: SymbolKind,
    fullRange: VRange
) extends DeclarationBlockSymbol:

  def asVSCDocumentSymbol =
    val symbol = DocumentSymbol(
      nameToken.rep,
      keyword.rep,
      kind,
      fullRange,
      nameToken.vscRange
    )
    symbol.children = children
      .map: child =>
        child.asSymbol(childrenKind)
      .toJSArray
    symbol

end BAMLDeclarationBlockSymbol
