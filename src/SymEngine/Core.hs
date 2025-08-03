{-# LANGUAGE PatternSynonyms #-}

-- {-# LANGUAGE ViewPatterns #-}
-- {-# LANGUAGE InstanceSigs #-}

module SymEngine.Core where

import Data.List (intercalate)
import Data.Ratio (denominator, numerator)
import Numeric.Natural (Natural)

type Symbol = String

data Expr
  = Val Rational
  | Var Symbol
  | Const Constant
  | Add [Expr]
  | Mul [Expr]
  | Pow Expr Expr -- Pow base exponent
  | DerivN Symbol Natural Expr
  | Integ Symbol (Maybe (Expr, Expr)) Expr
  | Fun Function
  deriving (Eq, Show)

data Constant = Pi | E deriving (Eq, Ord, Show)

data Function = Sin Expr | Cos Expr | LogBase Expr Expr deriving (Eq, Ord, Show)

pattern Neg :: Expr -> Expr
pattern Neg e = Mul [Val (-1), e]

pattern Recip :: Expr -> Expr
pattern Recip e = Pow e (Val (-1))

pattern Exp :: Expr -> Expr
pattern Exp e = Pow (Const E) e

pattern Deriv :: Symbol -> Expr -> Expr
pattern Deriv x e = DerivN x 1 e

pattern IndefInteg :: Symbol -> Expr -> Expr
pattern IndefInteg x e = Integ x Nothing e

pattern DefInteg :: Symbol -> Expr -> Expr -> Expr -> Expr
pattern DefInteg x a b e = Integ x (Just (a, b)) e

add :: Expr -> Expr -> Expr
add (Add xs) (Add ys) = Add (xs ++ ys)
add (Add xs) e = Add (xs ++ [e])
add e (Add xs) = Add (e : xs)
add e1 e2 = Add [e1, e2]

mul :: Expr -> Expr -> Expr
mul (Mul xs) (Mul ys) = Mul (xs ++ ys)
mul (Mul xs) e = Mul (xs ++ [e])
mul e (Mul xs) = Mul (e : xs)
mul e1 e2 = Mul [e1, e2]

instance Ord Expr where
  compare (Val a) (Val b) = compare a b
  compare (Val _) _ = LT
  compare (Const a) (Const b) = compare a b
  compare (Const _) (Val _) = GT
  compare (Const _) _ = LT
  compare (Mul as) (Mul bs) = compare (reverse as) (reverse bs)
  compare e@(Mul _) e'@(Var _) = compare e (Mul [e'])
  compare e@(Mul _) e'@(Add _) = compare e (Mul [e'])
  compare e@(Mul _) e'@(Pow _ _) = compare e (Mul [e'])
  compare e@(Mul _) e'@(DerivN _ _ _) = compare e (Mul [e'])
  compare e@(Mul _) e'@(Integ _ _ _) = compare e (Mul [e'])
  compare e@(Mul _) e'@(Fun _) = compare e (Mul [e'])
  compare (Pow b e) (Pow b' e') = compare (b, e) (b', e')
  compare e@(Pow _ _) e'@(Var _) = compare e (Pow e' 1)
  compare e@(Pow _ _) e'@(Add _) = compare e (Pow e' 1)
  compare e@(Pow _ _) e'@(DerivN _ _ _) = compare e (Pow e' 1)
  compare e@(Pow _ _) e'@(Integ _ _ _) = compare e (Pow e' 1)
  compare e@(Pow _ _) e'@(Fun _) = compare e (Pow e' 1)
  compare (Add as) (Add bs) = compare (reverse as) (reverse bs)
  compare e@(Add _) e'@(Var _) = compare e (Add [e'])
  compare e@(Add _) e'@(DerivN _ _ _) = compare e (Add [e'])
  compare e@(Add _) e'@(Integ _ _ _) = compare e (Add [e'])
  compare e@(Add _) e'@(Fun _) = compare e (Add [e'])
  compare (Var a) (Var b) = compare a b
  compare (Var _) (DerivN _ _ _) = LT
  compare (Var _) (Integ _ _ _) = LT
  compare (Var _) (Fun _) = LT
  compare (DerivN x n e) (DerivN y m e') = compare (x, n, e) (y, m, e')
  compare (DerivN _ _ _) (Integ _ _ _) = LT
  compare (DerivN _ _ _) (Fun _) = LT
  compare (Integ x range e) (Integ y range' e') = compare (x, range, e) (y, range', e')
  compare (Integ _ _ _) (Fun _) = LT
  compare (Fun f1) (Fun f2) = compare f1 f2
  compare a b =
    case compare b a of
      LT -> GT
      EQ -> EQ
      GT -> LT

instance Num Expr where
  (+) = add
  (*) = mul
  negate = Neg
  abs = error "abs not implemented for symbolic expressions"
  signum = error "signum not implemented for symbolic expressions"
  fromInteger = Val . fromInteger

instance Fractional Expr where
  e1 / e2 = e1 `mul` Recip e2
  fromRational = Val

instance Floating Expr where
  pi = Const Pi
  exp = Exp
  (**) = Pow
  sin = Fun . Sin
  cos = Fun . Cos
  tan e = sin e / cos e
  log e = Fun (LogBase (Const E) e)
  logBase base arg = Fun (LogBase base arg)

  asin = error "asin not implemented"
  acos = error "acos not implemented"
  atan = error "atan not implemented"
  sinh = error "sinh not implemented"
  cosh = error "cosh not implemented"
  asinh = error "asinh not implemented"
  acosh = error "acosh not implemented"
  atanh = error "atanh not implemented"

class Pretty a where
  pretty :: a -> String

instance Pretty Constant where
  pretty Pi = "Pi"
  pretty E = "e"

instance Pretty Function where
  pretty (Sin e) = "sin(" ++ pretty e ++ ")"
  pretty (Cos e) = "cos(" ++ pretty e ++ ")"
  pretty (LogBase (Const E) expo) = "ln(" ++ pretty expo ++ ")"
  pretty (LogBase (Val 10) expo) = "log(" ++ pretty expo ++ ")"
  pretty (LogBase base expo) = "log(" ++ pretty base ++ ", " ++ pretty expo ++ ")"

precedence :: Expr -> Int
precedence (Add _) = 20
precedence (Mul _) = 30
precedence (Pow _ _) = 40
precedence _ = 100

instance Pretty Expr where
  pretty = prettyExpr
    where
      prettyExpr :: Expr -> String
      prettyExpr = prettyExpr' 0

      prettyExpr' :: Int -> Expr -> String
      prettyExpr' parentPrec expr =
        let currPrec = precedence expr
            result = case expr of
              Val r -> prettyRational r
              Var s -> s
              Const c -> pretty c
              Add as -> intercalate " + " (prettyExpr' currPrec <$> as)
              Mul as -> intercalate " * " (prettyExpr' currPrec <$> as)
              Pow base expo -> prettyExpr' (currPrec + 1) base <> "^" <> prettyExpr' currPrec expo
              DerivN x n e -> case n of
                1 -> "d/d" <> show x <> "(" <> pretty e <> ")"
                _ -> "d^" <> show n <> "/d" <> show x <> "^" <> show n <> "(" <> pretty e <> ")"
              Integ x range e -> case range of
                Nothing -> "∫(" <> pretty e <> ") d" <> show x
                Just (a, b) -> "∫[" <> pretty a <> ", " <> pretty b <> "](" <> pretty e <> ") d" <> show x <> " "
              Fun f -> pretty f
         in if parentPrec >= currPrec
              then "(" <> result <> ")"
              else result

      prettyRational :: Rational -> String
      prettyRational r
        | denominator r == 1 = show (numerator r)
        | otherwise = "(" <> show (numerator r) <> "/" <> show (denominator r) <> ")"

emap :: (Expr -> Expr) -> Expr -> Expr
emap f (Val r) = f (Val r)
emap f (Var v) = f (Var v)
emap f (Const c) = f (Const c)
emap f (Add es) = f (Add (map (emap f) es))
emap f (Mul es) = f (Mul (map (emap f) es))
emap f (Pow e1 e2) = f (Pow (emap f e1) (emap f e2))
emap f (DerivN x n e) = f (DerivN x n (emap f e))
emap f (Integ x range e) = case range of
  Nothing -> f (Integ x Nothing (emap f e))
  Just (a, b) -> f (Integ x (Just (emap f a, emap f b)) (emap f e))
emap f (Fun fun) = f (Fun (emapFun f fun))

emapFun :: (Expr -> Expr) -> Function -> Function
emapFun f (Sin e) = Sin (emap f e)
emapFun f (Cos e) = Cos (emap f e)
emapFun f (LogBase b x) = LogBase (emap f b) (emap f x)

isInt :: Rational -> Bool
isInt r = denominator r == 1
