{-# LANGUAGE OverloadedStrings #-}

module Main where

import SymEngine.ABC
import SymEngine.Core
import SymEngine.Simplify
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
    "Simplify Tests"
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
        simplify (0 + x) --> x,
      testCase "addition with zero" $
        simplify (x + 0) --> x,
      testCase "zero multiplication" $
        simplify (0 * x) --> 0,
      testCase "multiplication with zero" $
        simplify (x * 0) --> 0,
      testCase "one multiplication" $
        simplify (1 * x) --> x,
      testCase "multiplication with one" $
        simplify (x * 1) --> x,
      testCase "rational addition" $
        simplify (fromRational (3 / 2) + fromRational (1 / 2)) --> 2,
      testCase "rational multiplication" $
        simplify (fromRational (2 / 3) * fromRational (3 / 4)) --> fromRational (1 / 2),
      testCase "negative one multiplication" $
        simplify ((-1) * x) --> negate x
    ]

-- Addition-specific tests
additionTests :: TestTree
additionTests =
  testGroup
    "Addition Simplification"
    [ testCase "like terms combination" $
        simplify (x + x) --> simplify (2 * x),
      testCase "coefficient combination" $
        simplify (2 * x + 3 * x) --> simplify (5 * x),
      testCase "mixed like terms" $
        simplify (x + 2 * x) --> simplify (3 * x),
      testCase "term ordering" $
        simplify (y + x) --> simplify (x + y), -- should be ordered
      testCase "nested addition flattening" $
        simplify ((x + y) + z) --> simplify (x + y + z),
      testCase "zero coefficient elimination" $
        simplify (0 * x + y) --> y,
      testCase "rational coefficients" $
        simplify (fromRational (1 / 2) * x + fromRational (1 / 3) * x)
          --> simplify (fromRational (5 / 6) * x),
      testCase "multiple zero additions" $
        simplify (x + 0 + 0 + y) --> simplify (x + y),
      testCase "coefficient extraction" $
        simplify (x + x + x) --> simplify (3 * x)
    ]

-- Multiplication-specific tests
multiplicationTests :: TestTree
multiplicationTests =
  testGroup
    "Multiplication Simplification"
    [ testCase "like base multiplication" $
        simplify (x * x) --> simplify (x ** 2),
      testCase "power combination" $
        simplify ((x ** 2) * (x ** 3)) --> simplify (x ** 5),
      testCase "base and power combination" $
        simplify (x * (x ** 2)) --> simplify (x ** 3),
      testCase "nested multiplication flattening" $
        simplify ((x * y) * z) --> simplify (x * y * z),
      testCase "distributive property with integer" $
        simplify (2 * (x + y)) --> simplify (2 * x + 2 * y),
      testCase "term ordering in multiplication" $
        simplify (y * x) --> simplify (x * y),
      testCase "rational multiplication" $
        simplify (fromRational (2 / 3) * fromRational (3 / 5)) --> fromRational (2 / 5),
      testCase "multiple one multiplications" $
        simplify (x * 1 * 1 * y) --> simplify (x * y),
      testCase "mixed coefficients" $
        simplify (2 * x * 3 * y) --> simplify (6 * x * y),
      testCase "zero at beginging" $
        simplify (0 * a * b) --> 0
    ]

-- Power rule tests
powerTests :: TestTree
powerTests =
  testGroup
    "Power Simplification"
    [ testCase "zero power" $
        simplify (x ** 0) --> 1,
      testCase "first power" $
        simplify (x ** 1) --> x,
      testCase "zero base (positive exponent)" $
        simplify (0 ** 2) --> 0,
      testCase "one base" $
        simplify (1 ** x) --> 1,
      testCase "power of power" $
        simplify ((x ** 2) ** 3) --> simplify (x ** 6),
      testCase "negative exponent" $
        simplify (2 ** (-1)) --> Val (1 / 2),
      testCase "power distribution over multiplication" $
        simplify ((x * y) ** 2) --> simplify (x ** 2 * y ** 2),
      testCase "rational base with negative exponent" $
        simplify ((3 / 4) ** (-1)) --> Val (4 / 3),
      testCase "power of multiplication with rational exponent" $
        simplify ((2 * x) ** 3) --> simplify (8 * x ** 3),
      testCase "exponential function" $
        simplify (exp 0) --> 1,
      testCase "exponential with power" $
        simplify (exp x ** 2) --> simplify (exp (2 * x))
    ]

-- Trigonometric function tests
trigonometricTests :: TestTree
trigonometricTests =
  testGroup
    "Trigonometric Simplification"
    [ testCase "sin(0)" $
        simplify (sin 0) --> 0,
      testCase "cos(0)" $
        simplify (cos 0) --> 1,
      testCase "sin(π)" $
        simplify (sin pi) --> 0,
      testCase "cos(π)" $
        simplify (cos pi) --> Val (-1),
      testCase "sin(2π)" $
        simplify (sin (2 * pi)) --> 0,
      testCase "cos(2π)" $
        simplify (cos (2 * pi)) --> 1,
      testCase "sin(π/2)" $
        simplify (sin (1 / 2 * pi)) --> 1,
      testCase "cos(π/2)" $
        simplify (cos (1 / 2 * pi)) --> 0,
      testCase "sin(3π/2)" $
        simplify (sin (3 / 2 * pi)) --> Val (-1),
      testCase "cos(3π/2)" $
        simplify (cos (3 / 2 * pi)) --> 0,
      testCase "sin(-π/2)" $
        simplify (sin (-(1 / 2 * pi))) --> Val (-1),
      testCase "cos(-π/2)" $
        simplify (cos (-(1 / 2 * pi))) --> 0,
      testCase "cos(4π)" $
        simplify (cos (4 * pi)) --> 1,
      testCase "sin(3π)" $ simplify (sin (3 * pi)) --> 0,
      testCase "cos(4π)" $ simplify (cos (4 * pi)) --> 1,
      testCase "sin(5π/2)" $ simplify (sin ((5 / 2) * pi)) --> 1,
      testCase "cos(9π/2)" $ simplify (cos ((9 / 2) * pi)) --> 0,
      testCase "sin(-5π/2)" $ simplify (sin ((-(5 / 2)) * pi)) --> Val (-1),
      testCase "cos(-6π)" $ simplify (cos (-(6 * pi))) --> 1,
      testCase "sin(100π)" $ simplify (sin (100 * pi)) --> 0,
      testCase "cos(101π)" $ simplify (cos (101 * pi)) --> Val (-1),
      testCase "sin(201π/2)" $ simplify (sin ((201 / 2) * pi)) --> 1,
      testCase "cos(999π/2)" $ simplify (cos ((999 / 2) * pi)) --> 0,
      testCase "sin of variable" $
        simplify (sin x) --> sin x,
      testCase "cos of variable" $
        simplify (cos x) --> cos x,
      testCase "tangent function" $
        simplify (tan 0) --> 0
    ]

-- Logarithmic function tests
logarithmicTests :: TestTree
logarithmicTests =
  testGroup
    "Logarithmic Simplification"
    [ testCase "log_b(1)" $
        simplify (logBase x 1) --> 0,
      testCase "log_b(b)" $
        simplify (logBase x x) --> 1,
      testCase "log_b(b^k)" $
        simplify (logBase x (x ** y)) --> y,
      testCase "natural log of 1" $
        simplify (log 1) --> 0,
      testCase "natural log of e" $
        simplify (log (exp 1)) --> 1,
      testCase "natural log of e^x" $
        simplify (log (exp x)) --> x,
      testCase "log base 10 of 1" $
        simplify (logBase 10 1) --> 0,
      testCase "log base 10 of 10" $
        simplify (logBase 10 10) --> 1,
      testCase "log base 10 of 10^x" $
        simplify (logBase 10 (10 ** x)) --> x,
      testCase "log of variable" $
        simplify (log x) --> log x,
      testCase "log base 2 of powers of 2" $
        simplify (logBase 2 (2 ** 5)) --> 5
    ]

-- Complex expression tests combining multiple rules
complexExpressionTests :: TestTree
complexExpressionTests =
  testGroup
    "Complex Expression Simplification"
    [ testCase "nested arithmetic" $
        simplify ((x + 0) * (y + 0)) --> simplify (x * y),
      testCase "distributive with simplification" $
        simplify (2 * (x + 0 + y)) --> simplify (2 * x + 2 * y),
      testCase "power and multiplication combination" $
        simplify (x * x * x) --> simplify (x ** 3),
      testCase "mixed powers" $
        simplify ((x ** 2) * x * (x ** (-1))) --> simplify (x ** 2),
      testCase "complex addition with coefficients" $
        simplify (3 * x + 2 * y + (-1) * x + y) --> simplify (2 * x + 3 * y),
      testCase "nested powers with multiplication" $
        simplify (((x * y) ** 2) * (x ** (-1))) --> simplify (x * y ** 2),
      testCase "trigonometric with arithmetic" $
        simplify (sin 0 + cos 0) --> 1,
      testCase "logarithmic with powers" $
        simplify (log (exp (x + y))) --> simplify (x + y),
      testCase "zero elimination in complex expression" $
        simplify (x * 0 + y * 1 + 0) --> y,
      testCase "multiple term combination" $
        simplify (x + x + x + x) --> simplify (4 * x),
      testCase "rational coefficient simplification" $
        simplify (fromRational (1 / 2) * x + fromRational (1 / 3) * x + fromRational (1 / 6) * x) --> x,
      testCase "power chain simplification" $
        simplify (((x ** 2) ** 3) ** fromRational (1 / 2)) --> simplify (x ** 3),
      testCase "mixed trigonometric values" $
        simplify (sin pi + cos 0 + sin (fromRational (1 / 2) * pi)) --> 2,
      testCase "complex logarithmic expression" $
        simplify (logBase 2 (2 ** (x + y))) --> simplify (x + y),
      testCase "distributive with powers" $
        simplify (3 * ((x ** 2) + (y ** 2)))
          --> simplify (3 * x ** 2 + 3 * y ** 2),
      testCase "nested exponentials" $
        simplify (exp (log x)) --> x,
      testCase "power of exponential" $
        simplify ((exp x) ** 2) --> simplify (exp (2 * x)),
      testCase "complex rational arithmetic" $
        simplify ((2 / 3) * (x + (3 / 2))) --> simplify ((2 / 3) * x + 1),
      testCase "multiple distributive operations" $
        simplify (2 * (x + y) + 3 * (x - y)) --> simplify (5 * x - y),
      testCase "power and addition interaction" $
        simplify ((x + 0) ** (1 + 0)) --> x
    ]