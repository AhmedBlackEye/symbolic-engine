{-# LANGUAGE LambdaCase #-}

module SymEngine.Simplify (simplify, simplify') where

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
    simplifyProduct = \case
      [Val r1, Val r2] -> emptyIfOne [Val (r1 * r2)]
      [0, _] -> [0]
      [_, 0] -> [0]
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
      [Val r, Add es']
        | isInt r -> [simplify' (Add (map (simplify' . (* Val r)) es'))]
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
  (Val n, Val (-1)) -> Val (1 / n)
  (Pow r s, n) -> simplify' (r ** simplify' (s * n))
  (Mul es, Val r) | isInt r -> simplify' (Mul (map (simplify' . (** Val r)) es))
  _ -> expr
simplify' (Fun f) = simplifyFun f
  where
    simplifyFun :: Function -> Expr
    simplifyFun f@(Sin e) = case e of
      Val 0 -> 0
      Mul [Val r, Const Pi]
        | isInt r -> 0
        | isInt ((r * 2 + 1) / 4) -> Val (-1)
        | isInt ((r * 2 - 1) / 4) -> Val (1)
      _ -> Fun f
    simplifyFun f@(Cos e) = case e of
      Val 0 -> 1
      Mul [Val r, Const Pi]
        | isInt r -> 0
        | isInt ((r * 2 - 1) / 4) -> Val (-1)
        | isInt ((r * 2 + 1) / 4) -> Val 1
      _ -> Fun f
    simplifyFun f@(LogBase base expo) = case (base, expo) of
      -- (1, _) -> undefined
      -- (Val r, _) | r <= 0 -> undefined
      -- (_, Val r) | r <= 0 -> undefined
      (_, 1) -> 0
      (b1, b2) | b1 == b2 -> 1
      (b1, Pow b2 k) | b1 == b2 -> k
      _ -> Fun f