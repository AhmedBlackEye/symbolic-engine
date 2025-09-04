{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DerivingVia #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module SymEngine.Patterns where

import SymEngine.Core
import SymEngine.ABC

import qualified Data.Map as M

-- data PExpr = PVal Expr | PVar String | PAdd [PExpr] | PMul [PExpr] -- | PPow PExpr PExpr

type Subst = M.Map String Expr

type Pattern = (Expr, [Symbol])
-- newtype Pattern = Pat Expr
--   deriving stock (Eq, Show)
--   deriving newtype (Num, Fractional, Floating)
--   deriving (Pretty) via Expr

-- unify :: Pattern -> Expr -> Maybe Subst
-- unify (pat, vars) expr = case (pat, expr) of
--   (Val v1, Val v2) | v1 == v2 -> Just M.empty
--   (Const v1, Const v2) | v1 == v2 -> Just M.empty

--   (Mul [pes], Mul [es]) -> Nothing
--   -- (Mul [Var x, pe], e) -> combineSubs (M.singleton x (Val 1)) =<< unify (Pat pe) e 

--   (Var var, e) -> Just (M.singleton var e)

--   _ -> Nothing

-- combineSubs :: Subst -> Subst -> Maybe Subst
-- combineSubs = undefined

-- linearPat :: Pattern
-- linearPat = (m*x + c, ["x"])

-- trigPythagrousPat :: Pattern
-- trigPythagrousPat = (sin x ** 2 + cos x ** 2, [])

-- quadraticPat :: Pattern
-- quadraticPat = (a*x**2 + b*x + c, ["x"])