{-# LANGUAGE FlexibleInstances #-}

module Part6.Tasks where

import qualified Data.Map as Map
import Util (notImplementedYet)

dropAt :: Int -> [a] -> [a]
dropAt i lst = take i lst ++ drop (i + 1) lst

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
  { sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map.Map (Int, Int) a
  }
  deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  transpose :: mx -> mx
  at :: mx -> Int -> Int -> Int
  minor :: mx -> Int -> Int -> mx
  width :: mx -> Int
  multiply :: mx -> mx -> mx

  -- Единичная матрица
  eye :: Int -> mx

  -- Матрица, заполненная нулями
  zero :: Int -> Int -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  transpose i = i
  at i _ _ = i
  minor i _ _ = 1
  width i = 1
  multiply = (*)
  eye _ = 1
  zero _ _ = 0

instance Matrix [[Int]] where
  transpose lst = foldr (zipWith (:)) (repeat []) lst
  at mx i j = mx !! i !! j
  minor mx i j = dropAt i (map (dropAt j) mx)
  width mx
    | length mx == 0 = 0
    | otherwise = length $ mx !! 0
  multiply mx1 mx2 = [[sum (zipWith (*) row col) | col <- transpose mx2] | row <- mx1]
  eye w = [[if i == j then 1 else 0 | j <- [0 .. w - 1]] | i <- [0 .. w - 1]]
  zero w h = replicate h (replicate w 0)

unwrapMaybe :: Maybe a -> a
unwrapMaybe (Just x) = x

isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust Nothing = False

instance Matrix (SparseMatrix Int) where
  transpose (SparseMatrix w h elem) = SparseMatrix h w (Map.fromList $ map (\((i, j), val) -> ((j, i), val)) $ Map.toList elem)
  at (SparseMatrix w h elem) i j = case (Map.lookup (i, j) elem) of
    Just val -> val
    Nothing -> 0
  minor (SparseMatrix w h elem) i j =
    SparseMatrix (w - 1) (h - 1) $
      Map.mapKeys (\(i', j') -> (if i' < i then i' else i' - 1, if j' < j then j' else j' - 1)) $
        Map.filterWithKey (\(i', j') _ -> i' /= i && j' /= j) elem
  width (SparseMatrix w _ _) = w
  multiply (SparseMatrix _ h1 elem1) (SparseMatrix w2 _ elem2) =
    SparseMatrix w2 h1 $
      Map.filter (/= 0) $
        Map.fromListWith (+) $
          concatMap (\((i1, j1), val1) -> (map unwrapMaybe (filter isJust $ map (\((i2, j2), val2) -> if j1 == i2 then Just ((i1, j2), val1 * val2) else Nothing) $ Map.toList elem2))) $
            Map.toList elem1
  eye w = SparseMatrix w w $ Map.fromList [((i, i), 1) | i <- [0 .. w - 1]]
  zero w h = SparseMatrix w h Map.empty

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix = multiply

-- Определитель матрицы
determinant :: (Matrix m) => m -> Int
determinant mx
  | width mx == 0 = 1
  | width mx == 1 = at mx 0 0
  | otherwise = sum [(-1) ^ j * (determinant $ minor mx 0 j) * (at mx 0 j) | j <- [0 .. (width mx) - 1]]
