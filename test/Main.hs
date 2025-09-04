{-# LANGUAGE OverloadedStrings #-}

module Main where

import SymEngine.ABC
import SymEngine.Core
import Test.Tasty
import Test.Tasty.HUnit

-- Wrapper type for pretty-printed expressions
newtype PrettyExpr = PrettyExpr Expr

instance Show PrettyExpr where
  show (PrettyExpr expr) = pretty expr

instance Eq PrettyExpr where
  (PrettyExpr e1) == (PrettyExpr e2) = e1 == e2

-- Custom assertion that uses pretty printing for better error messages
(-->) :: Expr -> Expr -> Assertion
actual --> expected = PrettyExpr actual @?= PrettyExpr expected

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "  Tests"
    [ arithmeticTests,
      additionTests,
      multiplicationTests,
      powerTests,
      trigonometricTests,
      logarithmicTests,
      complexExpressionTests
    ]

-- Basic arithmetic simplification tests
arithmeticTests :: TestTree
arithmeticTests =
  testGroup
    "Basic Arithmetic"
    [ testCase "zero addition" $
          (0 + x) --> x,
      testCase "addition with zero" $
          (x + 0) --> x,
      testCase "zero multiplication" $
          (0 * x) --> 0,
      testCase "multiplication with zero" $
          (x * 0) --> 0,
      testCase "one multiplication" $
          (1 * x) --> x,
      testCase "multiplication with one" $
          (x * 1) --> x,
      testCase "rational addition" $
          (fromRational (3 / 2) + fromRational (1 / 2)) --> 2,
      testCase "rational multiplication" $
          (fromRational (2 / 3) * fromRational (3 / 4)) --> fromRational (1 / 2),
      testCase "negative one multiplication" $
          ((-1) * x) --> negate x
    ]

-- Addition-specific tests
additionTests :: TestTree
additionTests =
  testGroup
    "Addition Simplification"
    [ testCase "like terms combination" $
          (x + x) -->   (2 * x),
      testCase "coefficient combination" $
          (2 * x + 3 * x) -->   (5 * x),
      testCase "mixed like terms" $
          (x + 2 * x) -->   (3 * x),
      testCase "term ordering" $
          (y + x) -->   (x + y), -- should be ordered
      testCase "nested addition flattening" $
          ((x + y) + z) -->   (x + y + z),
      testCase "zero coefficient elimination" $
          (0 * x + y) --> y,
      testCase "rational coefficients" $
          (fromRational (1 / 2) * x + fromRational (1 / 3) * x)
          -->   (fromRational (5 / 6) * x),
      testCase "multiple zero additions" $
          (x + 0 + 0 + y) -->   (x + y),
      testCase "coefficient extraction" $
          (x + x + x) -->   (3 * x)
    ]

-- Multiplication-specific tests
multiplicationTests :: TestTree
multiplicationTests =
  testGroup
    "Multiplication Simplification"
    [ testCase "like base multiplication" $
          (x * x) -->   (x ** 2),
      testCase "power combination" $
          ((x ** 2) * (x ** 3)) -->   (x ** 5),
      testCase "base and power combination" $
          (x * (x ** 2)) -->   (x ** 3),
      testCase "nested multiplication flattening" $
          ((x * y) * z) -->   (x * y * z),
      testCase "distributive property with integer" $
          (2 * (x + y)) -->   (2 * x + 2 * y),
      testCase "term ordering in multiplication" $
          (y * x) -->   (x * y),
      testCase "rational multiplication" $
          (fromRational (2 / 3) * fromRational (3 / 5)) --> fromRational (2 / 5),
      testCase "multiple one multiplications" $
          (x * 1 * 1 * y) -->   (x * y),
      testCase "mixed coefficients" $
          (2 * x * 3 * y) -->   (6 * x * y),
      testCase "zero at beginging" $
          (0 * a * b) --> 0
    ]

-- Power rule tests
powerTests :: TestTree
powerTests =
  testGroup
    "Power Simplification"
    [ testCase "zero power" $
          (x ** 0) --> 1,
      testCase "first power" $
          (x ** 1) --> x,
      testCase "zero base (positive exponent)" $
          (0 ** 2) --> 0,
      testCase "one base" $
          (1 ** x) --> 1,
      testCase "power of power" $
          ((x ** 2) ** 3) -->   (x ** 6),
      testCase "negative exponent" $
          (2 ** (-1)) --> Val (1 / 2),
      testCase "power distribution over multiplication" $
          ((x * y) ** 2) -->   (x ** 2 * y ** 2),
      testCase "rational base with negative exponent" $
          ((3 / 4) ** (-1)) --> Val (4 / 3),
      testCase "power of multiplication with rational exponent" $
          ((2 * x) ** 3) -->   (8 * x ** 3),
      testCase "exponential function" $
          (exp 0) --> 1,
      testCase "exponential with power" $
          (exp x ** 2) -->   (exp (2 * x))
    ]

-- Trigonometric function tests
trigonometricTests :: TestTree
trigonometricTests =
  testGroup
    "Trigonometric Simplification"
    [ testCase "sin(0)" $
          (sin 0) --> 0,
      testCase "cos(0)" $
          (cos 0) --> 1,
      testCase "sin(π)" $
          (sin pi) --> 0,
      testCase "cos(π)" $
          (cos pi) --> Val (-1),
      testCase "sin(2π)" $
          (sin (2 * pi)) --> 0,
      testCase "cos(2π)" $
          (cos (2 * pi)) --> 1,
      testCase "sin(π/2)" $
          (sin (1 / 2 * pi)) --> 1,
      testCase "cos(π/2)" $
          (cos (1 / 2 * pi)) --> 0,
      testCase "sin(3π/2)" $
          (sin (3 / 2 * pi)) --> Val (-1),
      testCase "cos(3π/2)" $
          (cos (3 / 2 * pi)) --> 0,
      testCase "sin(-π/2)" $
          (sin (-(1 / 2 * pi))) --> Val (-1),
      testCase "cos(-π/2)" $
          (cos (-(1 / 2 * pi))) --> 0,
      testCase "cos(4π)" $
          (cos (4 * pi)) --> 1,
      testCase "sin(3π)" $   (sin (3 * pi)) --> 0,
      testCase "cos(4π)" $   (cos (4 * pi)) --> 1,
      testCase "sin(5π/2)" $   (sin ((5 / 2) * pi)) --> 1,
      testCase "cos(9π/2)" $   (cos ((9 / 2) * pi)) --> 0,
      testCase "sin(-5π/2)" $   (sin ((-(5 / 2)) * pi)) --> Val (-1),
      testCase "cos(-6π)" $   (cos (-(6 * pi))) --> 1,
      testCase "sin(100π)" $   (sin (100 * pi)) --> 0,
      testCase "cos(101π)" $   (cos (101 * pi)) --> Val (-1),
      testCase "sin(201π/2)" $   (sin ((201 / 2) * pi)) --> 1,
      testCase "cos(999π/2)" $   (cos ((999 / 2) * pi)) --> 0,
      testCase "sin of variable" $
          (sin x) --> sin x,
      testCase "cos of variable" $
          (cos x) --> cos x,
      testCase "tangent function" $
          (tan 0) --> 0
    ]

-- Logarithmic function tests
logarithmicTests :: TestTree
logarithmicTests =
  testGroup
    "Logarithmic Simplification"
    [ testCase "log_b(1)" $
          (logBase x 1) --> 0,
      testCase "log_b(b)" $
          (logBase x x) --> 1,
      testCase "log_b(b^k)" $
          (logBase x (x ** y)) --> y,
      testCase "natural log of 1" $
          (log 1) --> 0,
      testCase "natural log of e" $
          (log (exp 1)) --> 1,
      testCase "natural log of e^x" $
          (log (exp x)) --> x,
      testCase "log base 10 of 1" $
          (logBase 10 1) --> 0,
      testCase "log base 10 of 10" $
          (logBase 10 10) --> 1,
      testCase "log base 10 of 10^x" $
          (logBase 10 (10 ** x)) --> x,
      testCase "log of variable" $
          (log x) --> log x,
      testCase "log base 2 of powers of 2" $
          (logBase 2 (2 ** 5)) --> 5
    ]

-- Complex expression tests combining multiple rules
complexExpressionTests :: TestTree
complexExpressionTests =
  testGroup
    "Complex Expression Simplification"
    [ testCase "nested arithmetic" $
          ((x + 0) * (y + 0)) -->   (x * y),
      testCase "distributive with simplification" $
          (2 * (x + 0 + y)) -->   (2 * x + 2 * y),
      testCase "power and multiplication combination" $
          (x * x * x) -->   (x ** 3),
      testCase "mixed powers" $
          ((x ** 2) * x * (x ** (-1))) -->   (x ** 2),
      testCase "complex addition with coefficients" $
          (3 * x + 2 * y + (-1) * x + y) -->   (2 * x + 3 * y),
      testCase "nested powers with multiplication" $
          (((x * y) ** 2) * (x ** (-1))) -->   (x * y ** 2),
      testCase "trigonometric with arithmetic" $
          (sin 0 + cos 0) --> 1,
      testCase "logarithmic with powers" $
          (log (exp (x + y))) -->   (x + y),
      testCase "zero elimination in complex expression" $
          (x * 0 + y * 1 + 0) --> y,
      testCase "multiple term combination" $
          (x + x + x + x) -->   (4 * x),
      testCase "rational coefficient simplification" $
          (fromRational (1 / 2) * x + fromRational (1 / 3) * x + fromRational (1 / 6) * x) --> x,
      testCase "power chain simplification" $
          (((x ** 2) ** 3) ** fromRational (1 / 2)) -->   (x ** 3),
      testCase "mixed trigonometric values" $
          (sin pi + cos 0 + sin (fromRational (1 / 2) * pi)) --> 2,
      testCase "complex logarithmic expression" $
          (logBase 2 (2 ** (x + y))) -->   (x + y),
      testCase "distributive with powers" $
          (3 * ((x ** 2) + (y ** 2)))
          -->   (3 * x ** 2 + 3 * y ** 2),
      testCase "nested exponentials" $
          (exp (log x)) --> x,
      testCase "power of exponential" $
          ((exp x) ** 2) -->   (exp (2 * x)),
      testCase "complex rational arithmetic" $
          ((2 / 3) * (x + (3 / 2))) -->   ((2 / 3) * x + 1),
      testCase "multiple distributive operations" $
          (2 * (x + y) + 3 * (x - y)) -->   (5 * x - y),
      testCase "power and addition interaction" $
          ((x + 0) ** (1 + 0)) --> x
    ]