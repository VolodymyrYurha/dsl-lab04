// A minimal stub of the 'vscode' module, used ONLY by `sbt test`.
//
// The real module exists only inside Visual Studio Code. The tests run in
// plain Node.js, so this stub provides the few classes that the parsers and
// the symbol tables need to construct positions, ranges, and diagnostics.
// If your tests need other classes of the vscode API, add them here.

class Position {
  constructor(line, character) {
    this.line = line;
    this.character = character;
  }
}

class Range {
  // Range(start, end) or Range(startLine, startCharacter, endLine, endCharacter)
  constructor(a, b, c, d) {
    if (a instanceof Position) {
      this.start = a;
      this.end = b;
    } else {
      this.start = new Position(a, b);
      this.end = new Position(c, d);
    }
  }
}

class Diagnostic {
  constructor(range, message, severity) {
    this.range = range;
    this.message = message;
    this.severity = severity;
  }
}

class Location {
  constructor(uri, range) {
    this.uri = uri;
    this.range = range;
  }
}

class DocumentSymbol {
  constructor(name, detail, kind, range, selectionRange) {
    this.name = name;
    this.detail = detail;
    this.kind = kind;
    this.range = range;
    this.selectionRange = selectionRange;
    this.children = [];
  }
}

class CodeLens {
  constructor(range, command) {
    this.range = range;
    this.command = command;
  }
}

const DiagnosticSeverity = { Error: 0, Warning: 1, Information: 2, Hint: 3 };

const SymbolKind = {
  File: 0, Module: 1, Namespace: 2, Package: 3, Class: 4, Method: 5,
  Property: 6, Field: 7, Constructor: 8, Enum: 9, Interface: 10, Function: 11,
  Variable: 12, Constant: 13, String: 14, Number: 15, Boolean: 16, Array: 17,
  Object: 18, Key: 19, Null: 20, EnumMember: 21, Struct: 22, Event: 23,
  Operator: 24, TypeParameter: 25
};

module.exports = {
  Position, Range, Diagnostic, Location, DocumentSymbol, CodeLens,
  DiagnosticSeverity, SymbolKind
};
