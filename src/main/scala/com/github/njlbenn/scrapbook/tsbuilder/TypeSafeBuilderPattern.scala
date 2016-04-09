package com.github.njlbenn.scrapbook.tsbuilder

/**
  * Taken from: http://blog.rafaelferreira.net/2008/07/type-safe-builder-pattern-in-scala.html
  */
object TypeSafeBuilderPattern {

  sealed abstract class Preparation
  case object Neat extends Preparation
  case object OnTheRocks extends Preparation
  case object WithWater extends Preparation

  sealed abstract class Glass
  case object Short extends Glass
  case object Tall extends Glass
  case object Tulip extends Glass

  case class OrderOfScotch(brand: String, mode: Preparation, isDouble: Boolean, glass: Option[Glass])

  object MutableStyle {
    class ScotchBuilder {
      private var theBrand: Option[String] = None
      private var theMode: Option[Preparation] = None
      private var theDoubleStatus: Option[Boolean] = None
      private var theGlass: Option[Glass] = None

      def withBrand(b: String): ScotchBuilder = { theBrand = Some(b); this }
      def withMode(p: Preparation): ScotchBuilder = { theMode = Some(p); this }
      def isDouble(b: Boolean): ScotchBuilder = { theDoubleStatus = Some(b); this }
      def withGlass(g: Glass): ScotchBuilder = { theGlass = Some(g); this }

      def build(): OrderOfScotch = new OrderOfScotch(theBrand.get, theMode.get, theDoubleStatus.get, theGlass)
    }

    def builder: ScotchBuilder = new ScotchBuilder
  }

  object ImmutableStyle {
    class ScotchBuilder(
      theBrand: Option[String],
      theMode: Option[Preparation],
      theDoubleStatus: Option[Boolean],
      theGlass: Option[Glass]
    ) {
      def withBrand(b: String): ScotchBuilder = new ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)
      def withMode(p: Preparation): ScotchBuilder = new ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)
      def isDouble(b: Boolean): ScotchBuilder = new ScotchBuilder(theBrand, theMode, Some(b), theGlass)
      def withGlass(g: Glass): ScotchBuilder = new ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))

      def build(): OrderOfScotch = new OrderOfScotch(theBrand.get, theMode.get, theDoubleStatus.get, theGlass)
    }

    def builder: ScotchBuilder = new ScotchBuilder(None, None, None, None)
  }

  object TypeSafeStyle {
    abstract class TRUE
    abstract class FALSE

    class ScotchBuilder[HB, HM, HD](
      val theBrand: Option[String],
      val theMode: Option[Preparation],
      val theDoubleStatus: Option[Boolean],
      val theGlass:Option[Glass]
    ) {
      def withBrand(b: String): ScotchBuilder[TRUE, HM, HD] =
        new ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)

      def withMode(p: Preparation): ScotchBuilder[HB, TRUE, HD] =
        new ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)

      def isDouble(b: Boolean): ScotchBuilder[HB, HM, TRUE] =
        new ScotchBuilder(theBrand, theMode, Some(b), theGlass)

      def withGlass(g: Glass): ScotchBuilder[HB, HM, HD] =
        new ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))
    }

    def builder: ScotchBuilder[FALSE, FALSE, FALSE] = new ScotchBuilder(None, None, None, None)

    implicit class EnableBuild(builder: ScotchBuilder[TRUE, TRUE, TRUE]) {
      def build(): OrderOfScotch =
        new OrderOfScotch(builder.theBrand.get, builder.theMode.get, builder.theDoubleStatus.get, builder.theGlass)
    }
  }

  val order3 = TypeSafeStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) withMode(Neat) build()
  //val typeUnsafeOrder = TypeSafeStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) build()
}
