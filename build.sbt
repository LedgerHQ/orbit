ThisBuild / scalaVersion := "3.6.2"

// https://mvnrepository.com/artifact/org.typelevel/cats-core
lazy val cats = "org.typelevel" %% "cats-core" % "2.12.0"

lazy val circe = "io.circe" %% "circe-core" % "0.14.10"

lazy val orbit = (project in file("modules/orbit"))
  .settings(libraryDependencies ++= Seq(cats, circe))
