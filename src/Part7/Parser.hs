{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}

module Part7.Parser where

import Control.Applicative (Alternative (..), asum)
import Control.Monad (ap, liftM2)
import Data.Functor (($>))

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f p = Parser $ (fmap $ fmap $ fmap f) $ runParser p

instance Applicative Parser where
  pure x = Parser $ \s -> Right (s, x)
  (<*>) = ap

instance Alternative Parser where
  x <|> y = Parser $ \s -> case runParser x s of
    Right v -> Right v
    Left xe -> case runParser y s of
      Right v -> Right v
      Left ye -> Left (xe ++ "; " ++ ye)
  empty = fail ""

instance Monad Parser where
  x >>= f = Parser $ \s -> case runParser x s of
    Left e -> Left e
    Right (s2, a) -> runParser (f a) s2

instance MonadFail Parser where
  fail = Parser . const . Left

(>>++) :: (Monad m) => m [a] -> m [a] -> m [a]
(>>++) = liftM2 (++)

infixr 1 >>++

(>>:) :: (Monad m) => m a -> m [a] -> m [a]
(>>:) = liftM2 (:)

infixr 1 >>:

assert :: Bool -> String -> Parser ()
assert pred err = if pred then return () else fail err

-- | Возвращает остаток
lookupP :: Parser String
lookupP = Parser $ \s -> Right (s, s)

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \case
  "" -> Right ("", ())
  s -> Left $ "EOF expected, but " ++ s ++ " found"

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \s -> case s of
  c : r -> Right (r, c)
  "" -> Left "Char expected, EOF found"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser Char
charP c = do
  c2 <- anyCharP
  assert (c == c2) $ "Expected " ++ (show c) ++ ", but found " ++ (show c2)
  return c

charFrmP :: (Foldable t, Functor t) => t Char -> Parser Char
charFrmP ss = asum $ charP <$> ss

-- | Пытается прочитать символ, удовлетворяющий предикату, если не получилось - ошибка
satP :: (Char -> Bool) -> Parser Char
satP pred = do
  c <- anyCharP
  assert (pred c) $ "Char " ++ (show c) ++ " does not satisfy the predicate"
  return c

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser String
stringP s = traverse charP s

strFrmP :: (Foldable t, Functor t) => t String -> Parser String
strFrmP ss = asum $ stringP <$> ss

starP :: Parser a -> Parser [a]
starP p = plusP p <|> return []

plusP :: Parser a -> Parser [a]
plusP p = liftM2 (:) p (starP p)

timesP :: Int -> Parser a -> Parser [a]
timesP cnt p = foldr (>>:) (return []) $ replicate cnt p

uptoP :: Int -> Parser a -> Parser [a]
uptoP cnt p
  | cnt <= 0 = return []
  | otherwise = liftM2 (:) p (uptoP (cnt - 1) p) <|> return []

betweenP :: Int -> Int -> Parser a -> Parser [a]
betweenP frm to p = timesP frm p >>++ uptoP (to - frm) p

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = sepBy1 p sepP <|> return []

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = liftM2 (:) p (starP $ (sepP >> p)) <* maybeP sepP

-- | Парсит p, если не получилось возвращает дефолтное значение
optP :: a -> Parser a -> Parser a
optP def p = p <|> return def

optP' :: (Monoid a) => Parser a -> Parser a
optP' = optP mempty

maybeP :: Parser a -> Parser (Maybe a)
maybeP p = optP Nothing (Just <$> p)

-- | Ожидает, что p вернет ошибку
failP :: Parser a -> Parser ()
failP p = Parser $ \s -> case runParser p s of
  Left _ -> Right (s, ())
  Right _ -> Left "Parse should fail"

constP :: String -> b -> Parser b
constP s b = stringP s $> b

noneP :: (Monoid a) => Parser a
noneP = return mempty

voidP :: Parser ()
voidP = noneP @()
