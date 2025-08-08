{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module SymEngine.Simplify where

import Data.Maybe (listToMaybe)
import Data.Ratio (numerator)
import Numeric.Natural (Natural)
import SymEngine.Core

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

simplify :: Expr -> Expr
simplify = emap simplify'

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
        | e1 == e2 -> emptyIfZero [simplify' (e1 * simplify' (Val n1 + Val n2))]
      [e1, Mul [Val n, e2]]
        | e1 == e2 -> emptyIfZero [simplify' (e1 * simplify' (Val n + 1))]
      [Mul [Val n, e1], e2]
        | e1 == e2 -> emptyIfZero [simplify' (e1 * simplify' (Val n + 1))]
      [e1, e2]
        | e1 == e2 -> [simplify' (e1 * 2)]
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
    simplifyProduct exprs
      | Val 0 `elem` exprs = [0]
    simplifyProduct exprs = case exprs of
      [Val r1, Val r2] -> emptyIfOne [Val (r1 * r2)]
      [1, e] -> [e]
      [e, 1] -> [e]
      [Mul es1, Mul es2] -> mergeProduct es1 es2
      [Mul es', e] -> mergeProduct es' [e]
      [e, Mul es'] -> mergeProduct [e] es'
      [Pow b1 expo1, Pow b2 expo2]
        | b1 == b2 -> emptyIfOne [simplify' (b1 ** simplify' (expo1 + expo2))]
      [e, Pow b expo]
        | e == b -> emptyIfOne [simplify' (b ** simplify' (expo + 1))]
      [Pow b expo, e]
        | e == b -> emptyIfOne [simplify' (b ** simplify' (expo + 1))]
      [Val r, Add es'] -> [simplify' (Add [simplify' (e * Val r) | e <- es'])]
      [e1, e2]
        | e1 == e2 -> [simplify' (e1 ** 2)]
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
  (Pow r s, n) -> simplify' (r ** simplify' (s * n))
  (Mul es, Val r) | isInt r -> simplify' $ Mul [simplify' (e ** Val r) | e <- es]
  (e1, Fun (LogBase e2 e3)) | e1 == e2 -> e3
  _ -> expr
simplify' (DerivN x n e) = diffN x n e
simplify' (Integ x range e) = case range of
  Just bounds -> integrateFrom x bounds e
  Nothing -> integrate x e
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
      Mul [Val r, Const Pi] -> simplifyFun $ Sin (Mul [Val (0.5 - r), pi])
      --   | isInt r -> 1
      --   | isInt ((r * 2 + 1) / 4) ->
      --   | isInt ((r * 2 - 1) / 4) -> Val 1
      _ -> Fun f
    simplifyFun (LogBase base expo) = case (base, expo) of
      -- (1, _) -> undefined
      -- (Val r, _) | r <= 0 -> undefined
      -- (_, Val r) | r <= 0 -> undefined
      (_, 1) -> 0
      (b1, b2) | b1 == b2 -> 1
      (b1, Pow b2 k) | b1 == b2 -> k
      (Val r1, Val r2)
        | Just n <- exactLog r1 r2 -> Val (toRational n)
      _ -> Fun f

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

-------------------------------- Calculus --------------------------------

diffN :: Symbol -> Natural -> Expr -> Expr
diffN x n e = foldl (const . diff x) e [1..n]

diff :: Symbol -> Expr -> Expr
diff x = simplify . diff' x 

diff' :: Symbol -> Expr -> Expr
diff' _ (Val _) = 0
diff' x (Var y)
  | x == y = 1
  | otherwise = 0
diff' _ (Const _) = 0
diff' x (Add es) = Add [diff' x e | e <- es]
diff' x (Mul es) = Add [Mul (take i es ++ diff' x e : drop (i + 1) es) | (i, e) <- zip [0 ..] es]
diff' x e@(Pow v w) = left + right
  where 
    left = diff' x v * w *  v ** (w - 1) 
    right = diff' x w * e * log v
diff' x (DerivN y n e)= diff' x (diffN y n e)
diff' x (Integ y range e) = case range of 
  Just (a, b) -> diff' x (integrateFrom' y (a, b) e)
  Nothing 
    | x == y -> e 
    | otherwise -> diff' x (integrate y e)
diff' x (Fun f) = case f of
  Sin e -> cos e * diff' x e
  Cos e -> (-1) * sin e * diff' x e
  LogBase v w -> case v of 
    Const E -> diff' x w / w
    _ -> diff' x (log w / log v)

integrate :: Symbol -> Expr -> Expr
integrate = undefined

-- constRule :: Symbol -> Expr -> Maybe Expr
-- constRule x e
--   | isFreeOf x e = Just e
--   | otherwise  = Nothing

-- linearRule :: Symbol -> Expr -> Maybe (Expr, Expr)
-- linearRule _ e@(Val _) = Just (0, e)
-- linearRule _ e@(Const _) = Just (0, e)
-- linearRule x e@(Var y)
--   | x == y = Just (1, 0)
--   | otherwise = Just (0, e)
-- linearRule x e@(Add es) = do 
--   f <- linearRule x (head es)
--   r <- linearRule x (simplify (e - head es))
--   pure (simplify (fst f + fst r), simplify (snd f + snd r))
-- linearRule x e@(Mul _)
--   | isFreeOf x e = Just (0, e)
--   | isFreeOf x e' = Just (e', 0)
--   | otherwise = Nothing
--   where 
--     e' = simplify (e / Var x)
-- linearRule x e = (0,) <$> constRule x e



-- isSinRule :: Symbol -> Expr -> Maybe Expr
-- isSinRule x (Sin e) = 

integrateFrom' :: Symbol -> (Expr, Expr) -> Expr -> Expr
integrateFrom' = undefined

integrateFrom :: Symbol -> (Expr, Expr) -> Expr -> Expr
integrateFrom = undefined

isFreeOf :: Symbol -> Expr -> Bool
isFreeOf _ (Val _) = True
isFreeOf _ (Const _) = True
isFreeOf x (Var y)
  | x == y = False
  | otherwise = True
isFreeOf x (Add es) = all (isFreeOf x) es 
isFreeOf x (Mul es) = all (isFreeOf x) es 
isFreeOf x (Pow v w) = isFreeOf x v && isFreeOf x w
isFreeOf x (DerivN _ _ e) = isFreeOf x e
isFreeOf x (Integ _ _ e) = isFreeOf x e
isFreeOf x (Fun f) = case f of
  Sin e -> isFreeOf x e
  Cos e -> isFreeOf x e
  LogBase v w -> isFreeOf x v && isFreeOf x w