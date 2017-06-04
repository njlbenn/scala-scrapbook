package com.github.njlbenn.scrapbook.tsbuilder

import TypeSafeBuilderPattern._

/**
  * The following are my alternative attempts based on the original post here:
  * http://blog.rafaelferreira.net/2008/07/type-safe-builder-pattern-in-scala.html
  */
object TypeSafeBuilderPatternRedux {

  /**
    * The original post mentions this as an approach that might be typical in Java. For completeness the following
    * provides one way we could implement type-safe building with muliple interfaces and without any unusual trickery
    * with the type system or with implicits
    */
  object MultipleInterfaces {

    trait CanAddBrand { def withBrand(b: String): CanAddMode }
    trait CanAddMode { def withMode(p: Preparation): CanAddDoubleStatus }
    trait CanAddDoubleStatus { def isDouble(b: Boolean): ScotchBuilder }

    class ScotchBuilder(
      theBrand: Option[String],
      theMode: Option[Preparation],
      theDoubleStatus: Option[Boolean],
      theGlass:Option[Glass]
    ) extends CanAddBrand with CanAddMode with CanAddDoubleStatus {
      def withBrand(b: String): CanAddMode =
        new ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)

      def withMode(p: Preparation): CanAddDoubleStatus =
        new ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)

      def isDouble(b: Boolean): ScotchBuilder =
        new ScotchBuilder(theBrand, theMode, Some(b), theGlass)

      def withGlass(g: Glass): ScotchBuilder =
        new ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))

      def build(): OrderOfScotch =
        new OrderOfScotch(theBrand.get, theMode.get, theDoubleStatus.get, theGlass)
    }

    def builder: CanAddBrand = new ScotchBuilder(None, None, None, None)
  }

  val order1 = MultipleInterfaces.builder withBrand("hi") withMode(Neat) isDouble(true) withGlass(Tall) build()

  /**
    * A slight variation on the MultipleInterfaces approach that makes more use
    * of Scala-specific features is to use multiple case classes. This approach
    * is inspired by the "Immutable Builder" section of Dick Wall's excellent
    * Scala Days 2014 talk entitled "Unsung Heroes: Less Fashionable Patterns in
    * Scala"
    */
  object MultipleCaseClasses {
    case object CanAddBrand {
      def withBrand(b: String): CanAddMode = CanAddMode(b)
    }
    case class CanAddMode(brand: String) {
      def withMode(p: Preparation): CanAddDoubleStatus = CanAddDoubleStatus(brand, p)
    }
    case class CanAddDoubleStatus(brand: String, mode: Preparation) {
      def isDouble(b: Boolean): CanBuildScotch = CanBuildScotch(brand, mode, b)
    }
    case class CanBuildScotch(
      brand: String,
      mode: Preparation,
      doubleStatus: Boolean,
      glass: Option[Glass] = None
    ) {
      def withGlass(g: Glass): CanBuildScotch = this.copy(glass = Some(g))
      def build(): OrderOfScotch = new OrderOfScotch(brand, mode, doubleStatus, glass)
    }
    val builder = CanAddBrand
  }

  val order1a = MultipleCaseClasses.builder withBrand("hi") withMode(Neat) isDouble(true) withGlass(Tall) build()

  /**
    * Instead of using an implicit conversion to add a `build()` method on valid ScotchBuilders (which was
    * the approach taken in the original post with implicit class `EnableBuild`), the approach here is to
    * directly add a `build()` method on ScotchBuilder but use an implicit type-equals (`=:=`) parameters
    * on that method to provide evidence that required properties have been set.
    */
  object TypeEqualsStyle {
    trait TRUE
    trait FALSE

    class ScotchBuilder[HB, HM, HD](
      theBrand: Option[String],
      theMode: Option[Preparation],
      theDoubleStatus: Option[Boolean],
      theGlass:Option[Glass]
    ) {
      def withBrand(b: String): ScotchBuilder[TRUE, HM, HD] =
        new ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)

      def withMode(p: Preparation): ScotchBuilder[HB, TRUE, HD] =
        new ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)

      def isDouble(b: Boolean): ScotchBuilder[HB, HM, TRUE] =
        new ScotchBuilder(theBrand, theMode, Some(b), theGlass)

      def withGlass(g: Glass): ScotchBuilder[HB, HM, HD] =
        new ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))

      def build()(implicit
        req1: HB =:= TRUE,
        req2: HM =:= TRUE,
        req3: HD =:= TRUE
      ): OrderOfScotch =
        new OrderOfScotch(theBrand.get, theMode.get, theDoubleStatus.get, theGlass)
    }

    def builder: ScotchBuilder[FALSE, FALSE, FALSE] = new ScotchBuilder(None, None, None, None)
  }

  val order2 = TypeEqualsStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) withMode(Neat) build()
  //val typeUnsafeOrder2 = TypeEqualsStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) build()

  import annotation.implicitNotFound

  /**
    * This approach is similar to the one above exception it wraps all three type-equals requirements in
    * a single trait `ProofOfValidOrder` so that we can write a custom @implicitNotFound message. Note this
    * trait is a phantom trait meaning we don't actually instantiate it.
    */
  object WrappedTypeEqualsStyle {
    abstract class TRUE
    abstract class FALSE

    @implicitNotFound(
      "Cannot build OrderOfScotch: methods `withBrand`, `withMode`, and `isDouble`" +
        "must be called on instance of ScotchBuilder"
    )
    trait ProofOfValidOrder[HasBrand, HasMode, HasDoubleStatus]
    implicit def proofOfValidOrder[HB, HM, HD](implicit
      req1: HB =:= TRUE,
      req2: HM =:= TRUE,
      req3: HD =:= TRUE
    ): ProofOfValidOrder[HB, HM, HD] = null // We will never need a usable instance of ProofOfValidOrder

    class ScotchBuilder[HB, HM, HD](
      theBrand: Option[String],
      theMode: Option[Preparation],
      theDoubleStatus: Option[Boolean],
      theGlass:Option[Glass]
    ) {
      def withBrand(b: String): ScotchBuilder[TRUE, HM, HD] =
        new ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)

      def withMode(p: Preparation): ScotchBuilder[HB, TRUE, HD] =
        new ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)

      def isDouble(b: Boolean): ScotchBuilder[HB, HM, TRUE] =
        new ScotchBuilder(theBrand, theMode, Some(b), theGlass)

      def withGlass(g: Glass): ScotchBuilder[HB, HM, HD] =
        new ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))

      def build()(implicit proof: ProofOfValidOrder[HB, HM, HD]): OrderOfScotch =
        new OrderOfScotch(theBrand.get, theMode.get, theDoubleStatus.get, theGlass)
    }

    def builder: ScotchBuilder[FALSE, FALSE, FALSE] = new ScotchBuilder(None, None, None, None)
  }

  val order3 = WrappedTypeEqualsStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) withMode(Neat) build()
  //val typeUnsafeOrder3 = WrappedTypeEqualsStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) build()

  /**
    * This approach is similar to the one above except it wraps the three type-equals requirements in
    * three separate implicit classes so that we can write a custom @implicitNotFound message for each
    * missing requirement of the builder.
    */
  object MultipleWrappedTypeEqualsStyle {
    abstract class TRUE
    abstract class FALSE

    @implicitNotFound("Cannot build OrderOfScotch: `withBrand must be called on instance of ScotchBuilder`")
    trait ProofOfBrand[HasBrand]
    implicit def proofOfBrand[HB](implicit ev: HB =:= TRUE): ProofOfBrand[HB] = null

    @implicitNotFound("Cannot build OrderOfScotch: `withMode` must be called on instance of ScotchBuilder")
    trait ProofOfMode[HasMode]
    implicit def proofOfMode[HM](implicit ev: HM =:= TRUE): ProofOfMode[HM] = null

    @implicitNotFound("Cannot build OrderOfScotch: `isDouble` must be called on instance of ScotchBuilder")
    trait ProofOfDoubleStatus[HasDoubleStatus]
    implicit def proofOfDoubleStatus[HD](implicit ev: HD =:= TRUE): ProofOfDoubleStatus[HD] = null

    class ScotchBuilder[HB, HM, HD](
      theBrand: Option[String],
      theMode: Option[Preparation],
      theDoubleStatus: Option[Boolean],
      theGlass:Option[Glass]
    ) {
      def withBrand(b: String): ScotchBuilder[TRUE, HM, HD] =
        new ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)

      def withMode(p: Preparation): ScotchBuilder[HB, TRUE, HD] =
        new ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)

      def isDouble(b: Boolean): ScotchBuilder[HB, HM, TRUE] =
        new ScotchBuilder(theBrand, theMode, Some(b), theGlass)

      def withGlass(g: Glass): ScotchBuilder[HB, HM, HD] =
        new ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))

      def build()(implicit
        proofOfBrand: ProofOfBrand[HB],
        proofOfMode: ProofOfMode[HM],
        proofOfDoubleStatus: ProofOfDoubleStatus[HD]
      ): OrderOfScotch =
        new OrderOfScotch(theBrand.get, theMode.get, theDoubleStatus.get, theGlass)
    }

    def builder: ScotchBuilder[FALSE, FALSE, FALSE] = new ScotchBuilder(None, None, None, None)
  }

  val order4 = MultipleWrappedTypeEqualsStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) withMode(Neat) build()
  //val typeUnsafeOrder4 = MultipleWrappedTypeEqualsStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) build()

  /**
    * This approach is similar to the original type-safe builder pattern introduced in the blog post, but it uses
    * type members instead of type parameters. Otherwise the approach is the same -- i.e. it uses an implicit class
    * `EnableBuild` to ensure the `build()` method can only be called on an instance of `ScotchBuilder` that has
    * all the appropriate members (i.e. brand, mode, double status) already set.
    */
  object TypeMembersStyle {
    abstract class TRUE
    abstract class FALSE

    abstract class ScotchBuilder(
      val theBrand: Option[String],
      val theMode: Option[Preparation],
      val theDoubleStatus: Option[Boolean],
      val theGlass:Option[Glass]
    ) { self =>
      type HB; type HM; type HD

      def withBrand(b: String): ScotchBuilder { type HB = TRUE; type HM = self.HM; type HD = self.HD } =
        new ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass) {
          type HB = TRUE; type HM = self.HM; type HD = self.HD
        }

      def withMode(p: Preparation): ScotchBuilder { type HB = self.HB; type HM = TRUE; type HD = self.HD } =
        new ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass) {
          type HB = self.HB; type HM = TRUE; type HD = self.HD
        }

      def isDouble(b: Boolean): ScotchBuilder { type HB = self.HB; type HM = self.HM; type HD = TRUE } =
        new ScotchBuilder(theBrand, theMode, Some(b), theGlass) {
          type HB = self.HB; type HM = self.HM; type HD = TRUE
        }

      def withGlass(g: Glass): ScotchBuilder { type HB = self.HB; type HM = self.HM; type HD = self.HD } =
        new ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g)) {
          type HB = self.HB; type HM = self.HM; type HD = self.HD
        }
    }

    def builder: ScotchBuilder = new ScotchBuilder(None, None, None, None) {
      type HB = FALSE; type HM = FALSE; type HD = FALSE
    }

    implicit class EnableBuild(builder: ScotchBuilder { type HB = TRUE; type HM = TRUE; type HD = TRUE }) {
      def build(): OrderOfScotch =
        new OrderOfScotch(builder.theBrand.get, builder.theMode.get, builder.theDoubleStatus.get, builder.theGlass)
    }

    val order5 = TypeMembersStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) withMode(Neat) build()
    //val typeUnsafeOrder5 = TypeMembersStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) build()
  }

  /**
    * This approach is similar to the one above except it uses the famous `Aux` pattern to make it easier to work
    * with type-members
    */
  object TypeMembersAuxStyle {
    abstract class TRUE
    abstract class FALSE

    abstract class ScotchBuilder(
      val theBrand: Option[String],
      val theMode: Option[Preparation],
      val theDoubleStatus: Option[Boolean],
      val theGlass:Option[Glass]
    ) {
      type HB; type HM; type HD

      def withBrand(b: String): ScotchBuilder.Aux[TRUE, HM, HD] =
        ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)

      def withMode(p: Preparation): ScotchBuilder.Aux[HB, TRUE, HD] =
        ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)

      def isDouble(b: Boolean): ScotchBuilder.Aux[HB, HM, TRUE] =
        ScotchBuilder(theBrand, theMode, Some(b), theGlass)

      def withGlass(g: Glass): ScotchBuilder.Aux[HB, HM, HD] =
        ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))
    }

    object ScotchBuilder {
      type Aux[HB0, HM0, HD0] = ScotchBuilder { type HB = HB0; type HM = HM0; type HD = HD0 }
      def apply[HB0, HM0, HD0](
        theBrand: Option[String],
        theMode: Option[Preparation],
        theDoubleStatus: Option[Boolean],
        theGlass: Option[Glass]
      ): Aux[HB0, HM0, HD0] =
        new ScotchBuilder(theBrand, theMode, theDoubleStatus, theGlass) { type HB = HB0; type HM = HM0; type HD = HD0 }
    }

    def builder: ScotchBuilder.Aux[FALSE, FALSE, FALSE] = ScotchBuilder(None, None, None, None)

    implicit class EnableBuild(builder: ScotchBuilder.Aux[TRUE, TRUE, TRUE]) {
      def build(): OrderOfScotch =
        new OrderOfScotch(builder.theBrand.get, builder.theMode.get, builder.theDoubleStatus.get, builder.theGlass)
    }

    val order6 = TypeMembersAuxStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) withMode(Neat) build()
    //val typeUnsafeOrder6 = TypeMembersAuxStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) build()
  }

  /**
    * This approach is similar to the previous two -- which in turn are similar to the original typesafe approach --
    * specifically in the use of an implicit class `EnableBuild` which ensures that the `build` method is only
    * available when all the required parts of the ScotchBuilder have been filled. This approach uses an intersection
    * type made up of phantom traits defining the required properties.
    */
  object IntersectionTypeStyle {
    trait HasBrand; trait HasMode; trait HasDoubleStatus; trait HasGlass
    type Required = HasBrand with HasMode with HasDoubleStatus

    abstract class ScotchBuilder(
      val theBrand: Option[String],
      val theMode: Option[Preparation],
      val theDoubleStatus: Option[Boolean],
      val theGlass:Option[Glass]
    ) {
      type Properties

      def withBrand(b: String): ScotchBuilder.Aux[Properties with HasBrand] =
        ScotchBuilder(Some(b), theMode, theDoubleStatus, theGlass)

      def withMode(p: Preparation): ScotchBuilder.Aux[Properties with HasMode] =
        ScotchBuilder(theBrand, Some(p), theDoubleStatus, theGlass)

      def isDouble(b: Boolean): ScotchBuilder.Aux[Properties with HasDoubleStatus] =
        ScotchBuilder(theBrand, theMode, Some(b), theGlass)

      def withGlass(g: Glass): ScotchBuilder.Aux[Properties with HasGlass] =
        ScotchBuilder(theBrand, theMode, theDoubleStatus, Some(g))
    }
    object ScotchBuilder {
      type Aux[P] = ScotchBuilder { type Properties = P }
      def apply[P](
        theBrand: Option[String],
        theMode: Option[Preparation],
        theDoubleStatus: Option[Boolean],
        theGlass: Option[Glass]
      ): Aux[P] = new ScotchBuilder(theBrand, theMode, theDoubleStatus, theGlass) { type Properties = P }
    }

    def builder: ScotchBuilder.Aux[Nothing] = ScotchBuilder(None, None, None, None)

    implicit class EnableBuild(builder: ScotchBuilder.Aux[_ <: Required]) {
      def build(): OrderOfScotch =
        new OrderOfScotch(builder.theBrand.get, builder.theMode.get, builder.theDoubleStatus.get, builder.theGlass)
    }
  }

  val order7 = IntersectionTypeStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) withMode(Neat) build()
  //val typeUnsafeOrder7 = TypeMembersAuxStyle.builder withBrand("hi") isDouble(false) withGlass(Tall) build()
}
