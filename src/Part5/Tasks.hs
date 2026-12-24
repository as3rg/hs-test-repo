module Part5.Tasks where

import Util (notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f a [] = a
myFoldl f a (h : t) = myFoldl f (f a h) t

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f a [] = a
myFoldr f a (h : t) = f h (myFoldr f a t)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr ((:) . f) []

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myFoldr ((++) . f) []

myConcat :: [[a]] -> [a]
myConcat = myConcatMap id

myReverse :: [a] -> [a]
myReverse = myFoldl (flip (:)) []

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr filt []
  where
    filt x l | p x = x : l
    filt _ l = l

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p = myFoldr part ([], [])
  where
    part x (l, r) | p x = (x : l, r)
    part x (l, r) = (l, x : r)
