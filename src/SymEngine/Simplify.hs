module SymEngine.Simplify where

import Data.Ratio (numerator)
import Numeric.Natural (Natural)
import SymEngine.Core

simplify :: Expr -> Expr
simplify = id 


-------------------------------- Extra Simplify --------------------------------

expandOne :: Expr -> Expr
expandOne (Mul exprs) = add expanded
  where
    toList :: Expr -> [Expr]
    toList (Add es) = es
    toList e = [e]

    expanded = foldr (liftA2 (*)) [1] (toList <$> exprs)

expandOne expr@(Pow a b) = case (a, b) of
  (Mul es, _) -> mul [ e ** b | e <- es]
  (_, Add es) -> mul [ a ** e | e <-es]
  (Add es, Val r) | isInt r -> expandMultinomial (numerator r) es
  _ -> expr
  where
    expandMultinomial :: Integer -> [Expr] -> Expr
    expandMultinomial n es 
      = add [ 
        fromIntegral (choose n comb) * mul (zipWith (**) es combExpr) 
        | comb <- compositions (fromIntegral (length es)) n, 
        let combExpr = map (Val . fromIntegral) comb]
expandOne (Fun (LogBase a b)) = case (a,b) of
  (_, Mul es ) -> add [logBase a e | e <- es]
  _ -> log a / log b
expandOne e = e

choose :: Integer -> [Integer] -> Integer
choose n ns = product [1 .. n] `div` product [product [1 .. n'] | n' <- ns]

compositions :: Integer -> Integer -> [[Integer]]
compositions 1 n = [[n]]
compositions k n 
  = [ x : rest | x <- [0 .. n], rest <- compositions (k - 1) (n - x)]

expandAll :: Expr -> Expr
expandAll = emap expandOne


-------------------------------- Calculus --------------------------------

diffN :: Symbol -> Natural -> Expr -> Expr
diffN x n e = foldl (const . diff x) e [1..n]

-- diff :: Symbol -> Expr -> Expr
-- diff x = simplify . diff' x 

-- diff' :: Symbol -> Expr -> Expr
-- diff' _ (Val _) = 0
-- diff' x (Var y)
--   | x == y = 1
--   | otherwise = 0
-- diff' _ (Const _) = 0
-- diff' x (Add es) = Add [diff' x e | e <- es]
-- diff' x (Mul es) = Add [Mul (take i es ++ diff' x e : drop (i + 1) es) | (i, e) <- zip [0 ..] es]
-- diff' x e@(Pow v w) = left + right
--   where 
--     left = diff' x v * w *  v ** (w - 1) 
--     right = diff' x w * e * log v
-- diff' x (DerivN y n e)= diff' x (diffN y n e)
-- diff' x (Integ y range e) = case range of 
--   Just (a, b) -> diff' x (integrateFrom' y (a, b) e)
--   Nothing 
--     | x == y -> e 
--     | otherwise -> diff' x (integrate y e)
-- diff' x (Fun f) = case f of
--   Sin e -> cos e * diff' x e
--   Cos e -> (-1) * sin e * diff' x e
--   LogBase v w -> case v of 
--     Const E -> diff' x w / w
--     _ -> diff' x (log w / log v)

diff :: Symbol -> Expr -> Expr
diff _ (Val _) = 0
diff x (Var y)
  | x == y = 1
  | otherwise = 0
diff _ (Const _) = 0
diff x (Add es) = add [diff x e | e <- es]
diff x (Mul es) = add [ mul (take i es ++ diff x e : drop (i + 1) es) | (i, e) <- zip [0 ..] es]
diff x e@(Pow v w) = left + right
  where
    left = diff x v * w *  v ** (w - 1)
    right = diff x w * e * log v
diff x (DerivN y n e)= diff x (diffN y n e)
diff x (Integ y range e) = case range of
  Just (a, b) -> diff x (integrateFrom' y (a, b) e)
  Nothing
    | x == y -> e
    | otherwise -> diff x (integrate y e)
diff x (Fun f) = case f of
  Sin e -> cos e * diff x e
  Cos e -> (-1) * sin e * diff x e
  LogBase v w -> case v of
    Const E -> diff x w / w
    _ -> diff x (log w / log v)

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