{-# LANGUAGE TypeApplications #-}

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

    where one :: Int; one = 1

unit_zero = do
    zero 1 1 @?= zz
    zero 2 1 @?= [[zz, zz]]
    zero 2 2 @?= [[zz, zz], [zz, zz]]
    zero 5 5 @?= SparseMatrix 5 5 (Data.Map.fromList ([]::[((Int, Int), Int)]))
    where zz :: Int; zz = 0

unit_multiply = do
    multiplyMatrix @[[Int]] [[1, 2, 3], [4, 5, 6]] [[7, 8], [9, 10], [11, 12]] @?= [[58, 64], [139, 154]]
    multiplyMatrix @Int 3 4 @?= 12
    let a = SparseMatrix @Int 2 2 $ Data.Map.fromList [((0, 0), 2), ((1, 1), 3)]
    multiplyMatrix a (eye 2) @?= a
    multiplyMatrix a (zero 2 2) @?= zero 2 2

unit_determinant = do
    determinant @Int (7 :: Int) @?= 7
    determinant @[[Int]] [[1, 2], [3, 4]] @?= (-2)
    determinant @[[Int]] [[1, 2, 3], [0, 4, 5], [1, 0, 6]] @?= 22
    determinant @[[Int]] [[1, 2], [2, 4]] @?= 0
    determinant @[[Int]] (eye 4) @?= 1
    determinant @[[Int]] [] @?= 1
