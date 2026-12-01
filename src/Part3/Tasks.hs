module Part3.Tasks where

import Util (notImplementedYet)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = map f [n ..]

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : map f (ff f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)

counter :: (Eq a) => [a] -> [(a, Int)] -> [(a, Int)]
counter [] state = state
counter [elem] state = map (\(a, count) -> if a == elem then (a, count + 1) else (a, count)) state
counter (e : t) state = counter t (counter [e] state)

sorter :: (a -> a -> Bool) -> [a] -> [a]
sorter _ [] = []
sorter f (h : t) = less ++ [h] ++ more
  where
    less = sorter f (filter (f h) t)
    more = sorter f (filter (not . f h) t)

charToDig :: Char -> Int
charToDig '0' = 0
charToDig '1' = 1
charToDig '2' = 2
charToDig '3' = 3
charToDig '4' = 4
charToDig '5' = 5
charToDig '6' = 6
charToDig '7' = 7
charToDig '8' = 8
charToDig '9' = 9

mostFreq :: [Int] -> Int
mostFreq lst =
  charToDig . fst . head . sorter (\(a, b) -> \(c, d) -> b < d) $ counter (concatMap show lst) init
  where
    init = [('0', 0), ('1', 0), ('2', 0), ('3', 0), ('4', 0), ('5', 0), ('6', 0), ('7', 0), ('8', 0), ('9', 0)]

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
contains :: (Eq a) => a -> [a] -> Bool
contains _ [] = False
contains x (h : t) = (x == h) || contains x t

uniq' :: (Eq a) => [a] -> [a] -> [a]
uniq' [] res = res
uniq' (h : t) res
  | contains h t || contains h res = uniq' t res
  | otherwise = uniq' t (h : res)

uniq lst = uniq' lst []

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l =
  zip results $ map (\res -> filter (\x -> f x == res) l) results
  where
    results = uniq $ map f l
