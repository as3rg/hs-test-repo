module Part3.Tasks where

import Data.Foldable (maximumBy)
import Data.Function (on)
import Data.List (sort)
import GHC.Natural (Natural)
import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = f <$> ff (+ 1) n

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq nums = maximumBy (compare `on` count) [0 .. 9]
  where
    digitsImpl 0 = []
    digitsImpl x = (x `mod` 10) : digitsImpl (x `div` 10)

    digits 0 = [0]
    digits x = digitsImpl $ abs x

    allDigits = nums >>= digits

    count x = length $ filter (== x) allDigits

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq = dedup
  where
    dedup [] = []
    dedup (h : t) = h : (dedup $ filter (/= h) t)

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l = do
  key <- keys
  let filtered = snd <$> filter ((== key) . fst) applies
  return (key, filtered)
  where
    applies = (\x -> (f x, x)) <$> l
    keys = uniq $ fst <$> applies
