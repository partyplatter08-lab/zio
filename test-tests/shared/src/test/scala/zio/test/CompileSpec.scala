package zio.test

import zio.test.Assertion._
import zio.test.TestAspect.scala2Only

object CompileSpec extends ZIOBaseSpec {

  def spec = suite("CompileSpec")(
    test("typeCheck must return Right if the specified string is valid Scala code") {
      assertZIO(typeCheck("1 + 1"))(isRight(anything))
    },
    test("typeCheck must return Left with an error message otherwise") {
      val scala212Expected = "value ++ is not a member of Int"
      val scala213Expected = scala212Expected + "\n" + "did you mean +?"
      if (TestVersion.isScala212) assertZIO(typeCheck("1 ++ 1"))(isLeft(equalTo(scala212Expected)))
      else if (TestVersion.isScala213) assertZIO(typeCheck("1 ++ 1"))(isLeft(equalTo(scala213Expected)))
      else assertZIO(typeCheck("1 ++ 1"))(isLeft(anything))
    },
    test("typeCheck expansion must use Left and Right from scala.util") {
      // if this does not compile the macro expansion probably picks up the wrong Left or Right
      case class Left(s: Nothing)
      case class Right(s: Nothing)
      val assertRight = assertZIO(typeCheck("1 + 1"))(isRight(anything))
      val assertLeft  = assertZIO(typeCheck("1 ++ 1"))(isLeft(anything))
      (assertLeft <*> assertRight).map { case (l, r) => l && r }
    },
    test("assertTrue in flatMap reports a directed Scala 2 diagnostic") {
      assertZIO(
        typeCheck("""
          import zio.{Scope, ZIO}

          new _root_.zio.test.ZIOSpecDefault {
            val foo = ZIO.succeed(1)

            override def spec: _root_.zio.test.Spec[_root_.zio.test.TestEnvironment with Scope, Any] =
              _root_.zio.test.suite("FooSuite")(
                _root_.zio.test.test("foo test")(
                  foo.flatMap(result => _root_.zio.test.assertTrue(result == 1))
                )
              )
          }
        """)
      )(
        isLeft(
          containsString("assertTrue cannot be returned directly from ZIO.flatMap on Scala 2") &&
            containsString("Use map or a for-comprehension yield for the final assertion")
        )
      )
    } @@ scala2Only,
    test("assertTrue can still be lifted in ZIO sequencing on Scala 2") {
      assertZIO(
        typeCheck("""
          import zio.{Scope, ZIO}

          new _root_.zio.test.ZIOSpecDefault {
            override def spec: _root_.zio.test.Spec[_root_.zio.test.TestEnvironment with Scope, Any] =
              _root_.zio.test.suite("FooSuite")(
                _root_.zio.test.test("foo test")(
                  {
                    val assertion: _root_.zio.UIO[_root_.zio.test.TestResult] =
                      ZIO.succeed(()) *> _root_.zio.test.assertTrue(true)
                    assertion
                  }
                )
              )
          }
        """)
      )(isRight(anything))
    } @@ scala2Only
  )
}
