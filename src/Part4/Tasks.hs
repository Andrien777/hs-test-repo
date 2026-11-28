module Part4.Tasks where

import Util (notImplementedYet)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a

infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
  reverse (reversed lst)
  where
    reversed REmpty = []
    reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist' :: [a] -> ReverseList a
listToRlist' [] = REmpty
listToRlist' (h : t) = listToRlist' t :< h
listToRlist lst = listToRlist' $ reverse lst

showContent :: (Show a) => ReverseList a -> String
showContent REmpty = ""
showContent (REmpty :< h) = show h
showContent (t :< h) = showContent t ++ "," ++ show h

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
  show lst = "[" ++ showContent lst ++ "]"

instance (Eq a) => Eq (ReverseList a) where
  (==) REmpty REmpty = True
  (==) REmpty _ = False
  (==) _ REmpty = False
  (==) (t1 :< h1) (t2 :< h2) = (h1 == h2) && (t1 == t2)

instance Semigroup (ReverseList a) where
  (<>) lst REmpty = lst
  (<>) lst (t :< h) = (lst <> t) :< h

instance Monoid (ReverseList a) where
  mempty = REmpty
  mappend = (<>)

instance Functor ReverseList where
  fmap f REmpty = REmpty
  fmap f (t :< h) = (fmap f t) :< f h

instance Applicative ReverseList where
  pure a = REmpty :< a
  (<*>) REmpty _ = REmpty
  (<*>) (t :< h) lst = (t <*> lst) <> (fmap h lst)

instance Monad ReverseList where
  (>>=) REmpty _ = REmpty
  (>>=) (t :< h) f = (t >>= f) <> f h
