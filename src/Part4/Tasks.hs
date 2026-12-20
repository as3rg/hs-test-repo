module Part4.Tasks where

import Control.Monad (ap)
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
listToRlist = reversed . reverse
  where
    reversed [] = REmpty
    reversed (h : t) = reversed t :< h

-- Реализуйте все представленные ниже классы (см. тесты)
instance (Show a) => Show (ReverseList a) where
  show l = "[" ++ showInner l ++ "]"
    where
      showInner REmpty = ""
      showInner (REmpty :< t) = show t
      showInner (h :< t) = showInner h ++ "," ++ show t

instance (Eq a) => Eq (ReverseList a) where
  REmpty == REmpty = True
  (h1 :< t1) == (h2 :< t2) = (t1 == t2) && (h1 == h2)
  _ == _ = False

instance Semigroup (ReverseList a) where
  l <> REmpty = l
  l <> (h :< t) = (l <> h) :< t

instance Monoid (ReverseList a) where
  mempty = REmpty

instance Functor ReverseList where
  fmap f REmpty = REmpty
  fmap f (h :< t) = fmap f h :< f t

instance Applicative ReverseList where
  pure = (REmpty :<)
  (<*>) = ap

instance Monad ReverseList where
  REmpty >>= f = REmpty
  (h :< t) >>= f = (h >>= f) <> (f t)
