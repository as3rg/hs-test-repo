module Part6.Tests where

import qualified Data.Map
import Part6.Tasks
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

unit_eye = do
  eye 1 @?= one
  eye 1 @?= [[one]]
  eye 1 @?= SparseMatrix 1 1 (Data.Map.fromList [((0, 0), one)])
  eye 2 @?= [[one, 0], [0, one]]
  eye 2 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), one), ((1, 1), one)])
  where
    one :: Int; one = 1

unit_zero = do
  zero 1 1 @?= zz
  zero 2 1 @?= [[zz, zz]]
  zero 2 2 @?= [[zz, zz], [zz, zz]]
  zero 5 5 @?= SparseMatrix 5 5 (Data.Map.fromList ([] :: [((Int, Int), Int)]))
  where
    zz :: Int; zz = 0

unit_matrixDimensions = do
  matWidth (7 :: Int) @?= 1
  matHeight (7 :: Int) @?= 1
  matWidth ([[1, 2, 3], [4, 5, 6]] :: [[Int]]) @?= 3
  matHeight ([[1, 2, 3], [4, 5, 6]] :: [[Int]]) @?= 2
  matWidth ([] :: [[Int]]) @?= 0
  matHeight ([] :: [[Int]]) @?= 0
  matWidth (SparseMatrix 3 2 Data.Map.empty :: SparseMatrix Int) @?= 3
  matHeight (SparseMatrix 3 2 Data.Map.empty :: SparseMatrix Int) @?= 2

unit_matrixMinor = do
  let matrix :: [[Int]]
      matrix = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]

  matMinor matrix 0 0 @?= [[5, 6], [8, 9]]
  matMinor matrix 1 2 @?= [[1, 2], [7, 8]]

  let m :: SparseMatrix Int
      m =
        SparseMatrix
          3
          3
          ( Data.Map.fromList
              [ ((0, 0), 1),
                ((0, 1), 2),
                ((0, 2), 3),
                ((1, 0), 4),
                ((1, 1), 5),
                ((1, 2), 6),
                ((2, 0), 7),
                ((2, 1), 8),
                ((2, 2), 9)
              ]
          )

  matMinor m 0 0 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 5), ((0, 1), 6), ((1, 0), 8), ((1, 1), 9)])
  matMinor m 1 1 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1), ((0, 1), 3), ((1, 0), 7), ((1, 1), 9)])

unit_multiplyMatrix = do
  multiplyMatrix (5 :: Int) 7 @?= 35
  multiplyMatrix ([[1, 2], [3, 4]] :: [[Int]]) [[5, 6], [7, 8]] @?= [[19, 22], [43, 50]]
  multiplyMatrix ([[1, 2, 3], [4, 5, 6]] :: [[Int]]) [[7, 8], [9, 10], [11, 12]] @?= [[58, 64], [139, 154]]
  multiplyMatrix (eye 2 :: [[Int]]) [[1, 2], [3, 4]] @?= [[1, 2], [3, 4]]

  let a :: SparseMatrix Int
      a = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1), ((0, 1), 2), ((1, 0), 3), ((1, 1), 4)])
      b :: SparseMatrix Int
      b = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 5), ((0, 1), 6), ((1, 0), 7), ((1, 1), 8)])

  multiplyMatrix a b @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 19), ((0, 1), 22), ((1, 0), 43), ((1, 1), 50)])

  let p :: SparseMatrix Int
      p = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1), ((1, 1), 2)])
      q :: SparseMatrix Int
      q = SparseMatrix 2 2 (Data.Map.fromList [((0, 1), 3), ((1, 0), 4)])

  multiplyMatrix p q @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 1), 3), ((1, 0), 8)])

unit_determinant = do
  determinant (5 :: Int) @?= 5
  determinant ([[7]] :: [[Int]]) @?= 7
  determinant ([[1, 2], [3, 4]] :: [[Int]]) @?= -2
  determinant ([[6, 1, 1], [4, -2, 5], [2, 8, 7]] :: [[Int]]) @?= -306
  determinant ([[1, 2, 3], [4, 5, 6], [7, 8, 9]] :: [[Int]]) @?= 0

  let m :: SparseMatrix Int
      m = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1), ((0, 1), 2), ((1, 0), 3), ((1, 1), 4)])

  determinant m @?= -2
