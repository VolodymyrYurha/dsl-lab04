import scala.sys.process._

lazy val scalajsSettings = Seq(
)

lazy val installDependencies = Def.task[Unit] {
  val base = (ThisProject / baseDirectory).value
  val log = (ThisProject / streams).value.log
  if (!(base / "node_module").exists) {
    val pb =
      new java.lang.ProcessBuilder("npm", "install")
        .directory(base)
        .redirectErrorStream(true)
    pb ! log
  }
}

lazy val open = taskKey[Unit]("open vscode")
def openVSCodeTask: Def.Initialize[Task[Unit]] =
  Def
    .task[Unit] {
      val base = (ThisProject / baseDirectory ).value
      val log = (ThisProject / streams).value.log

      val path = base.getCanonicalPath()
      println(path)
      // The official BAML extension, if installed, is disabled to avoid
      // conflicts with the language features of this project.
      Seq("code", s"""--extensionDevelopmentPath=${path}""", "--disable-extension=Boundary.baml-extension", "./data") ! log
      ()
    }
    .dependsOn(installDependencies)

lazy val root = project
  .in(file("."))
  .settings(
    Compile / npmDependencies ++= Seq(
      "@types/vscode" -> "1.146.0"
    ),
    scalaVersion := "3.9.0",
    // Warn about unused imports, but not in the generated vscode facades.
    scalacOptions ++= Seq("-Wunused:imports", "-Wconf:src=src_managed/.*:s"),
    moduleName := "vscode-scalajs-language-features",
    scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) },
    Compile / fastOptJS / artifactPath := baseDirectory.value / "out" / "extension.js",
    Compile / fullOptJS / artifactPath := baseDirectory.value / "out" / "extension.js",
    open := openVSCodeTask.dependsOn(Compile / fastOptJS).value,
    libraryDependencies += "org.parboiled" %%% "parboiled" % "2.5.1",
    libraryDependencies += "org.scalatest" %%% "scalatest" % "3.2.19" % Test,
    // The tests run in Node.js, where the vscode module does not exist: let
    // Node.js find the stub in src/test/js/vscode instead.
    Test / jsEnv := new org.scalajs.jsenv.nodejs.NodeJSEnv(
      org.scalajs.jsenv.nodejs.NodeJSEnv
        .Config()
        .withEnv(
          Map("NODE_PATH" -> (baseDirectory.value / "src" / "test" / "js").getAbsolutePath)
        )
    ),
    // ScalablyTyped cannot run the Scala >= 3.8 compiler in-process, so the
    // facades are generated as sources (into target/.../src_managed) and
    // compiled by this build. Source generation requires a custom package,
    // hence `facades.vscode.*` instead of the usual `typings.vscode.*`.
    // Only keep the parts of the std typings that vscode actually needs.
    stOutputPackage := "facades",
    stMinimize := Selection.AllExcept("vscode")
  )
  .enablePlugins(ScalaJSPlugin, ScalaJSBundlerPlugin, ScalablyTypedConverterGenSourcePlugin)
