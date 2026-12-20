module Part2.Tasks where

import Data.Maybe (fromMaybe)
import Util (notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term
  = IntConstant {intValue :: Int} -- числовая константа
  | Variable {varName :: String} -- переменная
  | BinaryTerm {op :: BinaryOp, lhv :: Term, rhv :: Term} -- бинарная операция
  deriving (Show, Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus

(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus

(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times

infixl 6 |+|

infixl 6 |-|

infixl 7 |*|

foldTerm :: (Int -> a) -> (String -> a) -> (BinaryOp -> a -> a -> a) -> Term -> a
foldTerm hInt hVar hBin = impl
  where
    impl IntConstant {intValue = i} = hInt i
    impl Variable {varName = v} = hVar v
    impl BinaryTerm {op = op, lhv = lhv, rhv = rhv} = hBin op (impl lhv) (impl rhv)

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar var rep = foldTerm IntConstant replace BinaryTerm
  where
    replace var2 | var == var2 = rep
    replace var2 = Variable var2

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate x = fromMaybe x $ IntConstant <$> foldTerm Just (\x -> Nothing) eval x
  where
    eval Plus = liftA2 (+)
    eval Minus = liftA2 (-)
    eval Times = liftA2 (*)
