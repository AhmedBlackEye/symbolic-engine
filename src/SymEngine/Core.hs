{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE InstanceSigs #-}

-- {-# LANGUAGE ViewPatterns #-}
-- {-# LANGUAGE InstanceSigs #-}

module SymEngine.Core where

import Data.List (intercalate)
import Data.Ratio (denominator, numerator)
import Numeric.Natural (Natural)
import Data.Maybe (listToMaybe)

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

add :: [Expr] -> Expr
add [] = error "Passed empty list to add"
add [e] = e
add es = simplify' (Add es)

mul :: [Expr] -> Expr
mul [] = error "Passed empty list to mul"
mul [e] = e
mul es = simplify' (Mul es)

mergeWith :: ([Expr] -> [Expr]) -> [Expr] -> [Expr] -> [Expr]
mergeWith _ ps [] = ps
mergeWith _ [] qs = qs
mergeWith f (p : ps) (q : qs) = case f [p, q] of
  [] -> mergeWith f ps qs
  [h] -> h : mergeWith f ps qs
  [p', q']
    | p == p' && q == q' -> p : mergeWith f ps (q : qs)
    | p == q' && q == p' -> q : mergeWith f (p : ps) qs
  _ -> error "merge: simplify returned > 2 elements"

simplify' :: Expr -> Expr
simplify' e@(Val _) = e
simplify' e@(Var _) = e
simplify' e@(Const _) = e
simplify' (Add es) = case simplifySum es of
  [] -> Val 0
  [u] -> u
  es' -> Add es'
  where
    simplifySum :: [Expr] -> [Expr]
    simplifySum = \case
      [Val r1, Val r2] -> emptyIfZero [Val (r1 + r2)]
      [0, e] -> [e]
      [e, 0] -> [e]
      [Add es1, Add es2] -> mergeSum es1 es2
      [Add es', e] -> mergeSum es' [e]
      [e, Add es'] -> mergeSum [e] es'
      [Mul [Val n1, e1], Mul [Val n2, e2]]
        | e1 == e2 -> emptyIfZero [ e1 * Val (n1 + n2)]
      [e1, Mul [Val n, e2]]
        | e1 == e2 -> emptyIfZero [e1 * Val (n + 1)]
      [Mul [Val n, e1], e2]
        | e1 == e2 -> emptyIfZero [e1 * Val (n + 1)]
      [e1, e2]
        | e1 == e2 -> [e1 * 2]
        | e2 < e1 -> [e2, e1]
        | otherwise -> [e1, e2]
      (Add ps : es') -> mergeSum ps (simplifySum es')
      (e : es') -> mergeSum [e] (simplifySum es')
      [] -> error "simplifySum: passed in []"

    emptyIfZero :: [Expr] -> [Expr]
    emptyIfZero [Val 0] = []
    emptyIfZero exprs = exprs

    mergeSum :: [Expr] -> [Expr] -> [Expr]
    mergeSum = mergeWith simplifySum
simplify' (Mul es) = case simplifyProduct es of
  [] -> Val 1
  [u] -> u
  es' -> Mul es'
  where
    simplifyProduct :: [Expr] -> [Expr]
    -- simplifyProduct exprs
    --   | Val 0 `elem` exprs = [0]
    simplifyProduct exprs = case exprs of
      [0, _] -> [0]
      [_, 0] -> [0]
      [Val r1, Val r2] -> emptyIfOne [Val (r1 * r2)]
      [1, e] -> [e]
      [e, 1] -> [e]
      [Mul es1, Mul es2] -> mergeProduct es1 es2
      [Mul es', e] -> mergeProduct es' [e]
      [e, Mul es'] -> mergeProduct [e] es'
      [Pow b1 expo1, Pow b2 expo2]
        | b1 == b2 -> emptyIfOne [b1 ** (expo1 + expo2)]
      [e, Pow b expo]
        | e == b -> emptyIfOne [b ** (expo + 1)]
      [Pow b expo, e]
        | e == b -> emptyIfOne [b ** (expo + 1)]
      [Val r, Add es'] -> [ add [ e * Val r | e <- es']]
      [e1, e2]
        | e1 == e2 -> [e1 ** 2]
        | e2 < e1 -> [e2, e1]
        | otherwise -> [e1, e2]
      (Mul ps : es') -> mergeProduct ps (simplifyProduct es')
      (e : es') -> mergeProduct [e] (simplifyProduct es')
      [] -> error "simplifyProduct: passed in []"

    emptyIfOne :: [Expr] -> [Expr]
    emptyIfOne [Val 1] = []
    emptyIfOne exprs = exprs

    mergeProduct :: [Expr] -> [Expr] -> [Expr]
    mergeProduct = mergeWith simplifyProduct
simplify' expr@(Pow base expo) = case (base, expo) of
  -- (0, 0) -> undefined
  -- (0, -1) -> undefined
  (0, _) -> 0
  (_, 0) -> 1
  (1, _) -> 1
  (e, 1) -> e
  (Val r, Val (-1)) -> Val (1 / r)
  (Val r, Val n) | isInt n -> Val (r ^^ numerator n)
  (Pow r s, n) -> r ** (s * n)
  (Mul es, Val r) | isInt r -> mul [e ** Val r | e <- es]
  (e1, Fun (LogBase e2 e3)) | e1 == e2 -> e3
  _ -> expr
-- simplify' (DerivN x n e) = diffN x n e
-- simplify' (Integ x range e) = case range of
--   Just bounds -> integrateFrom x bounds e
--   Nothing -> integrate x e
simplify' (Fun f) = simplifyFun f
  where
    simplifyFun :: Function -> Expr
    simplifyFun (Sin e) = case e of
      Val 0 -> 0
      Const Pi -> 0
      Mul [Val r, Const Pi]
        | isInt r -> 0
        | isInt ((r * 2 + 1) / 4) -> Val (-1)
        | isInt ((r * 2 - 1) / 4) -> Val 1
      _ -> Fun f
    simplifyFun (Cos e) = case e of
      Val 0 -> 1
      Const Pi -> Val (-1)
      Mul [Val r, Const Pi] -> sin (Val (0.5 - r) *  pi)
      --   | isInt r -> 1
      --   | isInt ((r * 2 + 1) / 4) ->
      --   | isInt ((r * 2 - 1) / 4) -> Val 1
      _ -> Fun f
    simplifyFun (LogBase a b) = case (a, b) of
      -- (1, _) -> undefined
      -- (Val r, _) | r <= 0 -> undefined
      -- (_, Val r) | r <= 0 -> undefined
      (_, 1) -> 0
      _ | a == b -> 1
      (_, Pow b2 k) -> k * logBase a b2
      (Val r1, Val r2)
        | Just n <- exactLog r1 r2 -> Val (toRational n)
      _ -> Fun f

simplify' e = e

-- Basic implementation for now
-- TODO handle edge cases instead of returning Nothing
exactLog :: Rational -> Rational -> Maybe Integer
exactLog base r
  | base <= 0 || r <= 0 = Nothing
  | base == 1 = if r == 1 then Just 0 else Nothing
  | r == 1 = Just 0
  | otherwise = listToMaybe [k | k <- candidates, base ^^ k == r]
  where
    approx = round $ logBase (fromRational base :: Double) (fromRational r)
    candidates = [approx - 2 .. approx + 2]

instance Ord Expr where
  compare :: Expr -> Expr -> Ordering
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
  e1 + e2 = add [e1, e2]
  e1 * e2 = mul [e1, e2]
  negate e = Val (-1) * e 
  abs = error "abs not implemented for symbolic expressions"
  signum = error "signum not implemented for symbolic expressions"
  fromInteger = Val . fromInteger

instance Floating Expr where
  pi = Const Pi
  exp = simplify' . Exp
  a ** b = simplify' (Pow a b)
  sin = simplify' . Fun . Sin
  cos = simplify' . Fun . Cos
  tan e = sin e / cos e
  log = simplify' . Fun . LogBase (Const E)
  logBase base arg = simplify' $ Fun (LogBase base arg)

  asin = error "asin not implemented"
  acos = error "acos not implemented"
  atan = error "atan not implemented"
  sinh = error "sinh not implemented"
  cosh = error "cosh not implemented"
  asinh = error "asinh not implemented"
  acosh = error "acosh not implemented"
  atanh = error "atanh not implemented"


instance Fractional Expr where
  recip e = e ** Val (-1) 
  -- e1 / e2 = simplify' $ e1 `mul` simplify' (Recip e2)
  fromRational = Val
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
