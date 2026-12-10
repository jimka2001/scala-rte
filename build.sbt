name := "scala-rte"

version := "0.1"

scalaVersion := "3.8.3"

libraryDependencies += "junit" % "junit" % "4.13.2" % "test"
libraryDependencies += "org.scalactic" %% "scalactic" % "3.2.18"
libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.18" % "test"
libraryDependencies += "org.scalacheck" %% "scalacheck" % "1.18.0"
libraryDependencies += "org.scalatestplus" %% "scalacheck-1-18" % "3.2.19.0" % "test"
libraryDependencies += "org.scalafx" %% "scalafx" % "26.0.0-R38"
libraryDependencies += "org.scala-lang.modules" %% "scala-parallel-collections" % "1.0.4"
libraryDependencies += "org.jboss" % "jboss-common-core" % "2.5.0.Final"
// libraryDependencies += "org.sameersingh.scalaplot" % "scalaplot" % "0.1"

libraryDependencies += "io.github.classgraph" % "classgraph" % "4.8.162"


//libraryDependencies += "org.typelevel" %% "spire" % "0.14.1"
//libraryDependencies += "org.typelevel" %% "spire" % "0.17.0-RC1"
libraryDependencies += "org.typelevel" %% "spire" % "0.18.0"

libraryDependencies += "ch.qos.logback" % "logback-classic" % "1.2.10"

scalacOptions ++= Seq(
  "-feature",
  "-deprecation"
)

scalacOptions ++= Seq(
  "--release", "21"
)

Test / parallelExecution := false


libraryDependencies += "org.typelevel" %% "cats-core" % "2.10.0"


libraryDependencies ++= Seq(
  "org.clojure" % "clojure" % "1.11.1"
  )

// Tests open no viewer.  To see the pictures:  sbt -Drte.view=true test
Test / testOptions ++= {
  var setHere = false
  Seq(
    Tests.Setup(() => if (sys.props.get("rte.view").isEmpty) { sys.props("rte.view") = "false"; setHere = true }),
    Tests.Cleanup(() => if (setHere) { sys.props.remove("rte.view"); setHere = false })
  )
}
