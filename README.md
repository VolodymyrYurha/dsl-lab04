# Template Code for Assignment 04B

This project shows how to implement IDE support for the Gothic Security external DSL in visual studio code (the code of Lectures 11 and 12), and has the template code for the BAML language features.

Please read carefully the assignment description.

It is based on [vscode-scalajs-hello](https://github.com/pme123/vscode-scalajs-hello), a port of the [helloworld-minimal-sample] to [ScalaJS], and on the extension [accessible-scala].

## What is in the template

* `common`: the positioned token `Token[+T]` and the `EntityDeclarationBlockSymbol` for document symbols, shared by the two DSLs.
* `gothicsecurity`: the Gothic Security DSL with its language features, as seen in the lectures.
* `baml`: the BAML DSL of Assignment 02.
  * `model`: the semantic model of Assignment 02, without the map types of the extension.
  * `externalDSL.BAMLTokens`: the tokens. Identifiers, literals, keywords, and symbols produce positioned tokens.
  * `externalDSL.BAMLRules` and `externalDSL.SymbolTable`: the parser with semantic actions and its symbol table. Redeclared names and redeclared members are reported as diagnostics; all the other errors fail the parser.
  * `language.BAMLLanguageFeatures`: the language features, for now only the diagnostics, with placeholders for some providers.
* `data`: some BAML scripts, and Miss Grant's controller.
* `src/test`: tests for the BAML tokens and parser, to check that the parser still works after your changes. Run them with `sbt test`. The tests run in Node.js, outside Visual Studio Code, using the small stub of the `vscode` module in `src/test/js/vscode`: they can check tokens, parsing results, and diagnostics, but not the language features in the editor. Some tests describe the behavior of the template: if an exercise asks you to change it, update them accordingly.

If you have the official BAML extension installed, the `open` task disables it in the Extension Host to avoid conflicts.

If you think you've found a bug, please send a post in iCorsi or an email to the instructor and TA. If you need help with any aspect of the software (compiler, IDE, ScalaJS, the Visual Studio Code APIs) please contact the instructor.

Remember to fill the `LLM_Declaration.md` file after you solved the assignment.

## Setup

* Clone this project, and then open VSCode in the `sbt` console:

      open

  This will run `fastOptJS`and then open the Extension Host of _VSCode_. It will open
  vscode on the `data` folder where there are the BAML scripts and a DSL script with Miss Grant's controller.

## Implementation Details

The main entry point for the `vscode` extension is in the `extension.scala` file, while the implementation of the language features can be found in `language.LanguageFeatures`. To implement such features the symbol table contains lots of additional functionalities, but it should be relatively easy for you to understand them.

## Features of the Gothic Security DSL

See [here](https://code.visualstudio.com/api/language-extensions/programmatic-language-features#language-features-listing) for a list of `vscode` language features and their documentation.

* Diagnostics support (for parsing and semantic errors like undefined names).
* Document symbol provider (for breadcrumbs);
* Definition provider (to jump to definition);
* CodeLens (to run assertions);

 ## How-To / Further Information

The project uses the following:

* **ScalaJS** for general coding: [ScalaJS]

* **ScalablyTyped** for JavaScript facades: [Scalably Typed]

  The Hello World only uses the `vscode` bindings. But you can use any other _Typescript_ binding supported by _ScalablyTyped_.

* **sbt** for building the project: [SBT]

* **scalajs-bundler** for bundling the JavaScript dependencies: [scalajs-bundler].

[accessible-scala]: https://marketplace.visualstudio.com/items?itemName=scala-center.accessible-scala
[helloworld-minimal-sample]: https://github.com/Microsoft/vscode-extension-samples/tree/master/helloworld-minimal-sample
[Scalably Typed]: https://github.com/oyvindberg/ScalablyTyped
[SBT]: https://www.scala-sbt.org
[ScalaJS]: http://www.scala-js.org
[scalajs-bundler]: https://github.com/scalacenter/scalajs-bundler
