module Part5.Tasks where

import Util (notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl _ curr [] = curr
myFoldl f curr (h : t) = myFoldl f (f curr h) t

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr _ curr [] = curr
myFoldr f curr (h : t) = f h (myFoldr f curr t)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f lst = myFoldr (\x -> \arr -> (f x) : arr) [] lst

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f lst = myFoldr (\x -> \arr -> (f x) ++ arr) [] lst

myConcat :: [[a]] -> [a]
myConcat lst = myFoldr (\x -> \arr -> x ++ arr) [] lst

myReverse :: [a] -> [a]
myReverse lst = myFoldl (\arr -> \x -> x : arr) [] lst

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p lst = myFoldr (\x -> \arr -> if p x then x : arr else arr) [] lst

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p lst = myFoldr (\x -> \(t, f) -> if p x then (x : t, f) else (t, x : f)) ([], []) lst
