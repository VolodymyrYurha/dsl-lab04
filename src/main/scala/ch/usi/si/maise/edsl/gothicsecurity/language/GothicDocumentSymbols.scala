package ch.usi.si.maise.edsl.gothicsecurity.language

import ch.usi.si.maise.edsl.common.Token
import ch.usi.si.maise.edsl.common.DeclarationBlockSymbol
import facades.vscode.mod.DocumentSymbol
import facades.vscode.mod.SymbolKind
import facades.vscode.mod.{ Range => VRange }
import ch.usi.si.maise.edsl.gothicsecurity.model.Name

/**
 * This is a block declaration for transitions - but unfortunately
 * it does not contain any children.
 */
case class TransitionsBlockSymbol(startingKeyword: Token[String], sourceState: Token[Name], fullRange: VRange) extends DeclarationBlockSymbol:
  def asVSCDocumentSymbol = 
    val selectionRange = VRange(startingKeyword.vscRange.start, sourceState.vscRange.end)
    val symbol = DocumentSymbol(s"${startingKeyword.rep} from ${sourceState.rep}", s"${startingKeyword.rep} from ${sourceState.rep}",
       SymbolKind.Enum, fullRange, startingKeyword.vscRange)
    symbol

end TransitionsBlockSymbol