module Part6.Tests where

import qualified Data.Map

import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Part6.Tasks

unit_eye = do
    eye 1 @?= one
    eye 1 @?= [[one]]
    eye 1 @?= SparseMatrix 1 1 (Data.Map.fromList [((0, 0), one)])
    eye 2 @?= [[one, 0], [0, one]]
    eye 2 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), one), ((1, 1), one)])

    where one :: Int; one = 1

unit_zero = do
    zero 1 1 @?= zz
    zero 2 1 @?= [[zz, zz]]
    zero 2 2 @?= [[zz, zz], [zz, zz]]
    zero 5 5 @?= SparseMatrix 5 5 (Data.Map.fromList ([]::[((Int, Int), Int)]))
    where zz :: Int; zz = 0

unit_multiplyMatrix = do
    multiplyMatrix one one @?= one
    multiplyMatrix one six @?= six
    multiplyMatrix a b @?= [[19, 22], [43, 50]]
    multiplyMatrix c d @?= [[58, 64], [139, 154]]
    multiplyMatrix (eye 3) e @?= e
    multiplyMatrix e (eye 3) @?= e
    multiplyMatrix sparseA sparseA @?=
        SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 5), ((0, 1), 8), ((1, 0), 8), ((1, 1), 13)])
    multiplyMatrix sparseA (eye 2) @?= sparseA

    where
        one :: Int; one = 1
        six :: Int; six = 6
        a :: [[Int]]; a = [[1, 2], [3, 4]]
        b :: [[Int]]; b = [[5, 6], [7, 8]]
        c :: [[Int]]; c = [[1, 2, 3], [4, 5, 6]]
        d :: [[Int]]; d = [[7, 8], [9, 10], [11, 12]]
        e :: [[Int]]; e = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
        sparseA :: SparseMatrix Int
        sparseA = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1), ((0, 1), 2), ((1, 0), 2), ((1, 1), 3)])

unit_determinant = do
    determinant one @?= one
    determinant five @?= five
    determinant single @?= 5
    determinant a @?= (-2)
    determinant singular @?= 0
    determinant diagonal @?= 24
    determinant triangular @?= 24
    determinant (eye 4 :: [[Int]]) @?= one
    determinant sparseSingle @?= 7
    determinant sparseA @?= (-2)
    determinant sparseDiagonal @?= 24

    where
        one :: Int; one = 1
        five :: Int; five = 5
        single :: [[Int]]; single = [[5]]
        a :: [[Int]]; a = [[1, 2], [3, 4]]
        singular :: [[Int]]; singular = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
        diagonal :: [[Int]]; diagonal = [[2, 0, 0], [0, 3, 0], [0, 0, 4]]
        triangular :: [[Int]]; triangular = [[1, 2, 3], [0, 4, 5], [0, 0, 6]]
        sparseSingle :: SparseMatrix Int
        sparseSingle = SparseMatrix 1 1 (Data.Map.fromList [((0, 0), 7)])
        sparseA :: SparseMatrix Int
        sparseA = SparseMatrix 2 2 (Data.Map.fromList [((0, 0), 1), ((0, 1), 2), ((1, 0), 3), ((1, 1), 4)])
        sparseDiagonal :: SparseMatrix Int
        sparseDiagonal = SparseMatrix 3 3 (Data.Map.fromList [((0, 0), 2), ((1, 1), 3), ((2, 2), 4)])
