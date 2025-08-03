module SymEngine.Calculus where

import GHC.Natural (Natural)
import SymEngine.Core

diffN :: Symbol -> Natural -> Expr -> Expr
diffN = undefined

integrate :: Symbol -> Expr -> Expr
integrate = undefined

integrateFrom :: Symbol -> (Expr, Expr) -> Expr -> Expr
integrateFrom = undefined