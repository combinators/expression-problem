import sbt.Keys._
import sbt.Resolver
/** Settings shared globally. **/
lazy val commonSettings = Seq(
  organization := "org.combinators",

  scalaVersion := "3.9.0",
  
  resolvers += Resolver.typesafeRepo("releases"),
  resolvers += Resolver.mavenCentral,

  Compile/scalacOptions ++= Seq(
    "-explain",
    "-unchecked",
    "-deprecation",
    "-feature",
    "-language:implicitConversions",
    "-language:higherKinds",
    "-Xkind-projector:underscores",
    "-Xno-enrich-error-messages",
  ),

  libraryDependencies ++= Seq(
    "commons-io"% "commons-io" % "2.22.0",
    "org.combinators" %% "templating" % "1.1.7",
    "org.scalactic" %% "scalactic" % "3.2.20" % "test",
    "org.scalatest" %% "scalatest" % "3.2.20" % "test",
    "org.typelevel" %% "cats-core" % "2.13.0",
    "org.typelevel" %% "cats-free" % "2.13.0",
    "org.typelevel" %% "cats-effect" % "3.7.1"
  ),
  evictionErrorLevel := Level.Info,
) 

lazy val publishSettings = Seq(
  homepage := Some(uri("https://combinators.org")),
  licenses := Seq("Apache 2" -> uri("http://www.apache.org/licenses/LICENSE-2.0.txt")),
  scmInfo := Some(ScmInfo(uri("https://www.github.com/combinators/expression-problem"), "scm:git:git@github.com:combinators/expression-problem.git")),
  developers := List(
    Developer("JanBessai", "Jan Bessai", "jan.bessai@tu-dortmund.de", uri("http://noprotocol.net")),
    Developer("heineman", "George T. Heineman", "heineman@wpi.edu", uri("http://www.cs.wpi.edu/~heineman")),
    Developer("BorisDuedder", "Boris Düdder", "boris.d@di.ku.dk", uri("http://duedder.net"))
  ),
  publishTo := {
    val centralSnapshots = "https://central.sonatype.com/repository/maven-snapshots/"
    if (isSnapshot.value) Some("central-snapshots" at centralSnapshots)
    else localStaging.value
  },
) ++ sys.env.get("PGP_KEY_HEX").map(h => usePgpKeyHex(h)).seq

lazy val noPublishSettings = Seq(
  publish := Seq.empty,
  publishLocal := Seq.empty,
  publishArtifact := false,
  publishTo := None,
  publish / skip := true,
)

lazy val root = (Project(id = "root", base = file(".")))
  .settings(noPublishSettings: _*)
  .aggregate(cogen, languageJava, languageInbetween, languageNewScala)

/** The code generation infrastructure used in languages.
  * Things in here are (DI, LI, AI).
  */
lazy val cogen = (Project(id = "cogen", base = file("cogen")))
  .settings(commonSettings: _*)
  .settings(
    moduleName := "expression-problem-cogen",
  )
  .settings(publishSettings: _*)


/** The core components to model expression problem code generators and domains.
  * Things in here are (DI, LI, AI).
  */
lazy val core = (Project(id = "core", base = file("core")))
  .settings(commonSettings: _*)
  .settings(noPublishSettings: _*)
  .settings(
    moduleName := "expression-problem-core",
  )
  .dependsOn(cogen)

lazy val approach = (Project(id = "approach", base = file("approach")))
  .settings(commonSettings: _*)
  .settings(noPublishSettings: _*)
  .settings(
    moduleName := "expression-problem-approach",
  )
  .dependsOn(cogen, core)


/** Template for a subproject for a specific domain named `domainName`.
  * These projects should be (DD, LI, AI).
  */
def standardDomainProject(domainName: String): Project =
  (Project(id = s"domain-$domainName", base = file(s"domain/$domainName")))
    .settings(commonSettings: _*)
    .settings(noPublishSettings: _*)
    .settings(
      moduleName := s"expression-problem-domain-$domainName"
    )
    .dependsOn(cogen, core)

/** The domain of math with arithmetic expressions. **/
lazy val domainMath = standardDomainProject("math")
/** The domain of geometric shapes. **/
lazy val domainShape = standardDomainProject("shape")

/** Template for a subproject for a specific language and its EP approaches.
  * Contains code in the set {DD, DI} x LD x {AD, AI}.
  */
def standardLanguageProject(languageName: String): Project =
  (Project(id = s"language-$languageName", base = file(s"language/$languageName")))
    .settings(commonSettings: _*)
    .settings(
      moduleName := s"expression-problem-language-$languageName",
    )
    .settings(publishSettings: _*)
    .dependsOn(cogen)

lazy val languageJava =
  standardLanguageProject("java")
  .settings(libraryDependencies += "com.github.javaparser" % "javaparser-core" % "3.28.2")

lazy val helloWorldProject: Project =
  (Project(id = s"helloWorld", base = file(s"helloworld")))
    .settings(commonSettings: _*)
    .settings(noPublishSettings: _*)
    .settings(
      moduleName := s"expression-problem-language-helloworld",
    )
    .dependsOn(cogen, languageJava, languageNewScala)

// first update general infra. for FFI
// second update Java code generation updates
// third then in-between
// fourth then newScala
lazy val dynamicProgramming: Project =
  (Project(id = s"dynamicProgramming", base = file(s"dynamicProgramming")))
    .settings(commonSettings: _*)
    .settings(noPublishSettings: _*)
    .settings(
      moduleName := s"expression-problem-language-dynamic-programming",
    )
    .dependsOn(cogen, languageJava, languageNewScala)

lazy val languageInbetween =
  standardLanguageProject("inbetween")

lazy val languageNewScala =
  standardLanguageProject("newScala")
    .dependsOn(languageInbetween)

lazy val builder =
  (Project(id = s"builder", base = file(s"builder")))
    .settings(commonSettings: _*)
    .settings(noPublishSettings: _*)
    .settings(
      moduleName := s"expression-problem-language-builder",
    )
    .dependsOn(core, cogen, approach, domainMath, domainShape, languageJava, languageNewScala, helloWorldProject)


