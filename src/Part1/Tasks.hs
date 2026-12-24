module Part1.Tasks where

import Util (notImplementedYet)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x | x < -pi / 2 = -(mySin $ x + pi)
mySin x | x > pi / 2 = -(mySin $ x - pi)
mySin x = sum $ take 1000 $ scanl (\l i -> -l * x * x / (2 * i) / (2 * i + 1)) x [1 ..]

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x | x < -pi / 2 = -(myCos $ x + pi)
myCos x | x > pi / 2 = -(myCos $ x - pi)
myCos x = sum $ take 1000 $ scanl (\l i -> -l * x * x / (2 * i) / (2 * i - 1)) 1 [1 ..]

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a 0 = abs a
myGCD a b = myGCD b (a `rem` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year = (day > 0) && (day <= bound month)
  where
    bound 1 = 31
    bound 2 = if leap year then 29 else 28
    bound 3 = 31
    bound 4 = 30
    bound 5 = 31
    bound 6 = 30
    bound 7 = 31
    bound 8 = 31
    bound 9 = 30
    bound 10 = 31
    bound 11 = 30
    bound 12 = 31
    bound _ = 0

    divs a b = (a `mod` b) == 0

    leap y | (y `divs` 400) = True
    leap y | (y `divs` 100) = False
    leap y | (y `divs` 4) = True
    leap y | otherwise = False

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow b 0 = 1
myPow b p | odd p = b * myPow b (p - 1)
myPow b p = myPow (b * b) (p `div` 2)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime x | x <= 1 = False
isPrime x = checkLoop x 2
  where
    checkLoop x y | x < y * y = True
    checkLoop x y = (x `mod` y /= 0) && checkLoop x (y + 1)

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea points = sumElems / 2
  where
    zipped = zip points (drop 1 $ cycle points)
    summands = map (\((x1, y1), (x2, y2)) -> x1 * y2 - x2 * y1) zipped
    sumElems = abs $ sum summands

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c
  | not correct = -1
  | otherwise = case cmp of
      GT -> 1
      EQ -> 2
      LT -> 0
  where
    m = max a $ max b c
    correct = a + b + c > 2 * m && a > 0 && b > 0 && c > 0
    cmp = compare (a * a + b * b + c * c) (2 * m * m)
