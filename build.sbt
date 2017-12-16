organization := "com.github.njlbenn"

name := "scala-scrapbook"

version := "0.1-SNAPSHOT"

scalaVersion := "2.11.8"

scalacOptions ++= Seq(
  "-deprecation",
  "-unchecked",
  "-feature",
  "-Xfatal-warnings",
  "-Xfuture",
  "-Xlint"
)

enablePlugins(JmhPlugin)
