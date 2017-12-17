lazy val scrapbookSettings = Seq(
  organization := "com.github.njlbenn",
  version := "0.1-SNAPSHOT",

  scalaVersion := "2.11.8",

  scalacOptions ++= Seq(
    "-deprecation",
    "-unchecked",
    "-feature",
    "-Xfatal-warnings",
    "-Xfuture",
    "-Xlint"
  )
)

lazy val root = project.in(file("."))
  .settings(name := "scala-scrapbook")
  .settings(scrapbookSettings: _*)
  .disablePlugins(JmhPlugin)
