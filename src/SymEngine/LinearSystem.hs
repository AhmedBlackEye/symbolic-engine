module SymEngine.LinearSystem where

import qualified Data.Vector as V
import SymEngine.Core

type Equation = (Expr, Expr)

type EquationSystem = [Equation]

type Matrix = V.Vector (V.Vector Expr)

type Row = V.Vector Expr

data Solution a = NoSol | UniqueSol (V.Vector a) | InfSols (V.Vector a) [Symbol] deriving (Show)

isZero :: Expr -> Bool
isZero (Val 0) = True
isZero _ = False

swapRows :: Matrix -> Int -> Int -> Matrix
swapRows mat i j
  | i == j = mat
  | otherwise = mat V.// [(i, mat V.! j), (j, mat V.! i)]

-- Find index of row with non-zero pivot in column k starting from row k
-- Returns Nothing if the entire column from k downward is zero
findPivotRow :: Matrix -> Int -> Maybe Int
findPivotRow mat k = (+ k) <$> V.findIndex (not . isZero . (V.! k)) (V.drop k mat)

updateMatrix :: Int -> Expr -> Expr -> Matrix -> Matrix
updateMatrix k pivot p_prev mat = V.imap updateRow mat
  where
    updateRow :: Int -> Row -> Row
    updateRow i row
      | i <= k = row
      | otherwise = V.imap (updateElm row) row

    updateElm :: Row -> Int -> Expr -> Expr
    updateElm row j elm
      | j <= k = Val 0
      | otherwise = (pivot * elm - a_ik * a_kj) / p_prev
      where
        pivotRow = mat V.! k
        a_ik = row V.! k
        a_kj = pivotRow V.! j

bareissElimination :: Matrix -> Maybe Matrix
bareissElimination mat
  | n == 0 = Just mat
  | otherwise = go mat (Val 1) 0
  where
    n = V.length mat

    go :: Matrix -> Expr -> Int -> Maybe Matrix
    go current p_prev k
      | k >= n - 1 = Just current
      | otherwise = do
          pivotIdx <- findPivotRow current k
          let swapped = swapRows current k pivotIdx
              pivot = swapped V.! k V.! k
              newRows = updateMatrix k pivot p_prev swapped
          go newRows pivot (k + 1)

-- Assumes triangular structure
isConsistent :: Matrix -> Bool
isConsistent mat = not $ V.any isInConsistant mat
  where
    rhsIndex = V.length (mat V.! 0) - 1

    isInConsistant :: Row -> Bool
    isInConsistant row = V.all isZero (V.init row) && (not . isZero) (row V.! rhsIndex)

solveSystem :: Matrix -> V.Vector Expr
solveSystem mat = foldr step initSols (zip [0 ..] (V.toList pivots))
  where
    nVars = V.length (mat V.! 0) - 1
    rhsIdx = nVars
    pivots = getPivots mat
    initSols = V.replicate nVars (Val 0) -- free vars default to 0
    step :: (Int, Maybe Int) -> V.Vector Expr -> V.Vector Expr
    step (_, Nothing) sols = sols
    step (rowIdx, Just c) sols = sols V.// [(c, val)]
      where
        row = mat V.! rowIdx
        rhs = row V.! rhsIdx
        diag = row V.! c
        knownSum = sum [(row V.! j) * (sols V.! j) | j <- [c + 1 .. nVars - 1]]
        val = (rhs - knownSum) / diag

getPivots :: Matrix -> V.Vector (Maybe Int)
getPivots = V.map (V.findIndex (not . isZero) . V.init)

-- Find free variables (columns without pivots)
findFreeVars :: Matrix -> [Symbol]
findFreeVars mat = ["t_" <> show i | i <- freeCols]
  where
    nVars = V.length (mat V.! 0) - 1
    pivotCols = V.catMaybes (getPivots mat)
    freeCols = filter (`notElem` pivotCols) [0 .. nVars - 1]

determineSol :: Matrix -> Solution Expr
determineSol mat
  | (not . isConsistent) mat = NoSol
  | nEqns == nVars = UniqueSol (solveSystem nonRedundantMat)
  | otherwise = InfSols (solveSystem nonRedundantMat) (findFreeVars nonRedundantMat)
  where
    nonRedundantMat = V.filter (not . V.all isZero) mat
    nVars = V.length (mat V.! 0) - 1
    nEqns = V.length nonRedundantMat

solveLinearSystem :: Matrix -> Row -> Solution Expr
solveLinearSystem coeffs rhs = maybe NoSol determineSol (bareissElimination augmented)
  where
    augmented = V.zipWith V.snoc coeffs rhs

testUnique1 :: IO ()
testUnique1 = do
  let coeffs = V.fromList [V.fromList [Val 1, Val 2], V.fromList [Val 3, Val 4]]
  let rhs = V.fromList [Val 5, Val 6]
  let result = solveLinearSystem coeffs rhs
  putStrLn "Test 1 - 2x2 Unique Solution:"
  print result

-- Expected: UniqueSol [Val (-1), Val (3)]

testUnique2 :: IO ()
testUnique2 = do
  let coeffs =
        V.fromList
          [ V.fromList [Val 2, Val 1, Val (-1)],
            V.fromList [Val (-3), Val (-1), Val 2],
            V.fromList [Val (-2), Val 1, Val 2]
          ]
  let rhs = V.fromList [Val 8, Val (-11), Val (-3)]
  let result = solveLinearSystem coeffs rhs
  putStrLn "Test 2 - 3x3 Unique Solution:"
  print result

-- Expected: UniqueSol [Val 2, Val 3, Val (-1)]

testNoSolution :: IO ()
testNoSolution = do
  let coeffs =
        V.fromList
          [ V.fromList [Val 1, Val 2],
            V.fromList [Val 1, Val 2]
          ]
  let rhs = V.fromList [Val 3, Val 4]
  let result = solveLinearSystem coeffs rhs
  putStrLn "Test 3 - No Solution (Inconsistent):"
  print result

-- Expected: NoSol

testInfinite1 :: IO ()
testInfinite1 = do
  let coeffs =
        V.fromList
          [ V.fromList [Val 1, Val 2, Val 3],
            V.fromList [Val 0, Val 1, Val 2]
          ]
  let rhs = V.fromList [Val 4, Val 5]
  let result = solveLinearSystem coeffs rhs
  putStrLn "Test 5 - Infinite Solutions (2x3):"
  print result

-- Expected: InfSols [particular] [freeVar]
-- particular = [Val (-6), Val 5, Val 0] or similar
-- freeVar = [Symbol "t_2"]