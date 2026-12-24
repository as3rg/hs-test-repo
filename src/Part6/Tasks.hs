{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}

module Part6.Tasks where

import Control.Monad (liftM2)
import Data.Function ((&))
import Data.Map (Map, delete, empty, findWithDefault, insert)
import Util (notImplementedYet)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
  { sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map (Int, Int) a
  }
  deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
  matZero :: Int -> Int -> mx
  matWidth :: mx -> Int
  matHeight :: mx -> Int
  matGet :: mx -> Int -> Int -> Int
  matSet :: mx -> Int -> Int -> Int -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  matZero _ _ = 0
  matWidth _ = 1
  matHeight _ = 1
  matGet mx _ _ = mx
  matSet _ _ _ v = v

instance Matrix [[Int]] where
  matZero w h = replicate h $ replicate w 0

  matWidth [] = 0
  matWidth (x : _) = length x
  matHeight = length

  matGet mx i j = mx !! i !! j
  matSet mx i j v = mapAt i (mapAt j $ const v) mx
    where
      mapAt k f l = case splitAt k l of
        (pre, cur : post) -> pre ++ (f cur : post)
        (pre, []) -> pre

instance Matrix (SparseMatrix Int) where
  matZero w h = SparseMatrix w h empty
  matWidth = sparseMatrixWidth
  matHeight = sparseMatrixHeight

  matGet mx i j = findWithDefault 0 (i, j) (sparseMatrixElements mx)
  matSet mx i j v = mx {sparseMatrixElements = upd (sparseMatrixElements mx)}
    where
      upd = if v == 0 then delete (i, j) else insert (i, j) v

-- Реализуйте следующие функции
-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = foldr (\i m -> matSet m i i 1) (matZero w w) [0 .. w - 1]

-- -- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero = matZero

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix l r = foldr updElem (matZero w h) idxs
  where
    h = matHeight l
    w = matWidth r

    idxs = liftM2 (,) [0 .. h - 1] [0 .. w - 1]

    row m i = (\j -> matGet m i j) <$> [0 .. matWidth m - 1]
    col m j = (\i -> matGet m i j) <$> [0 .. matHeight m - 1]
    elem i j = sum $ zipWith (*) (row l i) (col r j)

    updElem (i, j) m = matSet m i j (elem i j)

matMinor :: (Matrix m) => m -> Int -> Int -> m
matMinor m i j = foldr move (matZero (w - 1) (h - 1)) idxs
  where
    h = matHeight m
    w = matWidth m

    idxs = liftM2 (,) [0 .. h - 2] [0 .. w - 2]

    move (i', j') m' = matSet m' i' j' $ case (i' < i, j' < j) of
      (True, True) -> matGet m i' j'
      (True, False) -> matGet m i' (j' + 1)
      (False, True) -> matGet m (i' + 1) j'
      (False, False) -> matGet m (i' + 1) (j' + 1)

-- Определитель матрицы
determinant :: (Matrix m) => m -> Int
determinant m = if h == 1 && w == 1 then matGet m 0 0 else sum cofactors
  where
    h = matHeight m
    w = matWidth m

    hors = [(0, i) | i <- [0 .. w - 1]]
    vers = [(i, 0) | i <- [0 .. h - 1]]

    idxs = if length hors < length vers then hors else vers

    coeff i j f = matGet m i j * f * if odd (i + j) then -1 else 1

    cofactors = (\(i, j) -> (coeff i j $ determinant $ matMinor m i j)) <$> idxs
