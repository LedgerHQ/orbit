inThisBuild(
  Seq(
    resolvers += "JFrog Maven virtual" at "https://jfrog.ledgerlabs.net/artifactory/virtual-maven-all-green",
    credentials += Credentials(
      "Artifactory Realm",
      "jfrog.ledgerlabs.net",
      sys.env("JFROG_USER"),
      sys.env("JFROG_TOKEN")
    ),
    publishTo                              := Some(
      "JFrog" at "https://jfrog.ledgerlabs.net/artifactory/bbs-maven-release-green/"
    ),
    organization                           := "co.ledger.orbit",
    organizationName                       := "Ledger",
    organizationHomepage                   := Some(url("https://www.ledger.com")),
    description                            := IO.read(file("README.md")),
    startYear                              := Some(2024),
    homepage                               := Some(url("https://github.com/LedgerHQ/orbit")),
    licenses += "Proprietary software"     -> url("https://www.ledger.com"),
    versionScheme                          := Some("semver-spec"),
    dynverSeparator                        := "-",
    scalafmtAll                            := true,
    scalafmtOnCompile                      := true,
    scalaVersion                           := "3.9.0",
    Compile / doc / sources                := Seq.empty,
    Compile / packageDoc / publishArtifact := false
  )
)

// Versions managed by the BOM are declared as "*", which the eviction checker reports as binary incompatible
// between modules of this build.
ThisBuild / evictionErrorLevel := Level.Warn

// Ledger Scala BOM: manages the versions of the libraries declared with version "*"
lazy val `ledger-bom` = ("co.ledger.bom" % "platform-default" % "0.0.16").pomOnly()

lazy val bomSettings = Seq(libraryDependencies += `ledger-bom`)

lazy val `cats`                = "org.typelevel" %% "cats-core"           % "*"
lazy val `cats-effect-testkit` = "org.typelevel" %% "cats-effect-testkit" % "*"

lazy val `circe`         = "io.circe" %% "circe-core"    % "*"
lazy val `circe-literal` = "io.circe" %% "circe-literal" % "*"
lazy val `circe-parser`  = "io.circe" %% "circe-parser"  % "*"

lazy val `fs2` = "co.fs2" %% "fs2-core" % "*"

// Not managed by the BOM
lazy val `fs2-data-json-circe`         = "org.gnieh"  %% "fs2-data-json-circe"         % "1.14.1"
lazy val `fs2-data-json-interpolators` = "org.gnieh"  %% "fs2-data-json-interpolators" % "1.14.1"
lazy val `http4s-fs2-data-json`        = "org.http4s" %% "http4s-fs2-data-json"        % "0.4.0"

lazy val `http4s-circe`        = "org.http4s" %% "http4s-circe"        % "0.23.38"
lazy val `http4s-client`       = "org.http4s" %% "http4s-client"       % "0.23.38"
lazy val `http4s-ember-client` = "org.http4s" %% "http4s-ember-client" % "0.23.38"
lazy val `http4s-server`       = "org.http4s" %% "http4s-server"       % "0.23.38"

lazy val `otel4s-core`                 = "org.typelevel" %% "otel4s-core"                 % "*"
lazy val `otel4s-sdk-testkit`          = "org.typelevel" %% "otel4s-sdk-testkit"          % "*"
lazy val `otel4s-semconv`              = "org.typelevel" %% "otel4s-semconv"              % "*"
lazy val `otel4s-semconv-experimental` = "org.typelevel" %% "otel4s-semconv-experimental" % "*"

lazy val `munit`             = "org.scalameta" %% "munit"             % "*"
lazy val `munit-cats-effect` = "org.typelevel" %% "munit-cats-effect" % "*"

lazy val `slf4j-simple` = "org.slf4j" % "slf4j-simple" % "*"

lazy val `jmh-core`        = "org.openjdk.jmh" % "jmh-core"                 % "1.37"
lazy val `jmh-annotations` = "org.openjdk.jmh" % "jmh-generator-annprocess" % "1.37"

lazy val root = (project in file("."))
  .settings(name := "orbit", publish := false, publishLocal := false)
  .aggregate(
    `orbit-core`,
    `orbit-http4s`,
    `orbit-fs2-data`,
    `orbit-otel4s`,
    `orbit-batcher`,
    `orbit-it`,
    `orbit-jdkhttp`
  )

lazy val `orbit-core` = project
  .in(file("modules/core"))
  .settings(bomSettings)
  .settings(libraryDependencies ++= Seq(cats, circe, `circe-parser` % Test, munit % Test))

lazy val `orbit-http4s` = (project in file("modules/http4s"))
  .settings(bomSettings)
  .dependsOn(`orbit-core`)
  .settings(
    libraryDependencies ++= Seq(
      `http4s-client`,
      `http4s-server`,
      `http4s-circe`,
      `munit`             % Test,
      `munit-cats-effect` % Test,
      `circe-literal`     % Test
    )
  )

lazy val `orbit-jdkhttp` = (project in file("modules/jdkhttp"))
  .settings(bomSettings)
  .dependsOn(`orbit-core`)
  .settings(
    libraryDependencies ++= Seq(
      `circe-parser`,
      `munit`             % Test,
      `munit-cats-effect` % Test,
      `circe-literal`     % Test
    )
  )

lazy val `orbit-fs2-data` = (project in file("modules/fs2-data"))
  .settings(bomSettings)
  .dependsOn(`orbit-core`, `orbit-http4s`)
  .settings(
    libraryDependencies ++= Seq(
      `fs2-data-json-circe`,
      `fs2-data-json-interpolators`,
      `http4s-fs2-data-json`,
      `munit`             % Test,
      `munit-cats-effect` % Test,
      `circe-literal`     % Test
    )
  )

lazy val `orbit-otel4s` = (project in file("modules/otel4s"))
  .settings(bomSettings)
  .dependsOn(`orbit-core`)
  .settings(
    libraryDependencies ++= Seq(
      `otel4s-core`,
      `otel4s-semconv`,
      `otel4s-semconv-experimental`,
      `munit`              % Test,
      `munit-cats-effect`  % Test,
      `otel4s-sdk-testkit` % Test
    )
  )

lazy val `orbit-batcher` = (project in file("modules/batcher"))
  .settings(bomSettings)
  .dependsOn(`orbit-core`)
  .settings(
    libraryDependencies ++= Seq(
      `fs2`,
      `munit`               % Test,
      `munit-cats-effect`   % Test,
      `cats-effect-testkit` % Test
    )
  )

lazy val `orbit-it` = (project in file("tests/it"))
  .settings(bomSettings)
  .dependsOn(`orbit-core`, `orbit-http4s`)
  .settings(publish := false, publishLocal := false)
  .settings(
    libraryDependencies ++= Seq(
      `munit`               % Test,
      `munit-cats-effect`   % Test,
      `cats-effect-testkit` % Test,
      `http4s-ember-client` % Test,
      `slf4j-simple`        % Test
    )
  )

lazy val `orbit-bench` = (project in file("modules/bench"))
  .settings(bomSettings)
  .dependsOn(`orbit-core`)
  .enablePlugins(JmhPlugin)
  .settings(
    libraryDependencies ++= Seq(`jmh-core`, `jmh-annotations`)
  )
