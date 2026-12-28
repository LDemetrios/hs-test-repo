{-# LANGUAGE FlexibleInstances #-}

module Part6.Tasks where

import Data.Map (Map)
import qualified Data.Map as Map

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix
    { sparseMatrixWidth    :: Int,
      sparseMatrixHeight   :: Int,
      sparseMatrixElements :: Map (Int, Int) a
    }
    deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    -- Width and height; entry uses zero-based column and row indices.
    dimensions :: mx -> (Int, Int)
    entry :: mx -> Int -> Int -> Int
    tabulate :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    dimensions _ = (1, 1)
    entry x 0 0 = x
    entry _ _ _ = error "Index out of bounds"
    tabulate 1 1 f = f 0 0
    tabulate _ _ _ = error "Scalar is of size 1x1"

instance Matrix [[Int]] where
    dimensions [] = (0, 0)
    dimensions rows@(row : _)
        | all ((== length row) . length) rows = (length row, length rows)
        | otherwise = error "Ragged matrix"

    entry rows x y = rows !! y !! x

    tabulate w h f = [[f x y | x <- [0 .. w - 1]] | y <- [0 .. h - 1]]

instance Matrix (SparseMatrix Int) where
    dimensions m = (sparseMatrixWidth m, sparseMatrixHeight m)

    entry m x y = Map.findWithDefault 0 (x, y) $ sparseMatrixElements m

    tabulate w h f
        | w < 0 || h < 0 = error "Negative matrix size"
        | otherwise =
            SparseMatrix w h $
                Map.fromList [((x, y), v) | y <- [0 .. h - 1], x <- [0 .. w - 1], let v = f x y, v /= 0]


-- Реализуйте следующие функции
-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = tabulate w w $ \x y -> if x == y then 1 else 0

-- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero w h = tabulate w h $ const $ const 0

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix a b
    | wa /= hb = error "Incompatible dimensions"
    | otherwise = tabulate wb ha $ \x y -> sum [entry a k y * entry b x k | k <- [0 .. wa - 1]]
    where
        (wa, ha) = dimensions a
        (wb, hb) = dimensions b

-- Определитель матрицы
determinant :: (Matrix m) => m -> Int
determinant m
    | w /= h = error "Not a square matrix"
    | otherwise = det [[entry m x y | x <- [0 .. w - 1]] | y <- [0 .. h - 1]]
    where
        (w, h) = dimensions m

        det []           = 1
        det (row : rows) = sum $ map (subdet rows) $ zip [0 ..] row

        subdet other (i, value) = value * det (map (remove i) other) * if even i then 1 else -1

        remove i xs = take i xs ++ drop (i + 1) xs
