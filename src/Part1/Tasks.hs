module Part1.Tasks where

import Data.List (sort)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = taylor r r 1
    where
        r = normalize x
        taylor total term n =
            let next = -term * r * r / fromIntegral (2 * n * (2 * n + 1))
             in if abs next < 1e-16 then total else taylor (total + next) next (n + 1)

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos a = taylor 1 1 1
    where
        x = normalize a
        taylor total term n =
            let next = -term * x * x / fromIntegral ((2 * n - 1) * 2 * n)
             in if abs next < 1e-16 then total else taylor (total + next) next (n + 1)

normalize :: Double -> Double
normalize a = a - fromInteger (round $ a / 2 / pi) * 2 * pi

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a 0 = abs a
myGCD a b = myGCD b $ mod a b

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year = month >= 1 && month <= 12 && day >= 1 && day <= days
    where
        leap = year `mod` 400 == 0 || year `mod` 4 == 0 && year `mod` 100 /= 0
        days
            | month == 2                 = if leap then 29 else 28
            | month `elem` [4, 6, 9, 11] = 30
            | otherwise                  = 31

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow = powAcc 1
    where
        powAcc _ _ n | n < 0 = error "Negative exponent"
        powAcc a _ 0         = a
        powAcc a x 1         = x * a
        powAcc a x n         = powAcc (a * if odd n then x else 1) (x * x) (div n 2)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n = n >= 2 && check 2
    where
        check d
            | d > n `div` d  = True
            | n `mod` d == 0 = False
            | otherwise      = check $ d + 1

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea []                    = 0
shapeArea points@(first : rest) = (0.5 *) $ abs $ sum [x * v - u * y | ((x, y), (u, v)) <- zip points (rest ++ [first])]

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
    | x + y <= z              = -1
    | abs difference <= 1e-12 = 2
    | difference > 0          = 1
    | otherwise               = 0
    where
        [x, y, z]  = sort [a, b, c]
        difference = (x / z) * (x / z) + (y / z) * (y / z) - 1
