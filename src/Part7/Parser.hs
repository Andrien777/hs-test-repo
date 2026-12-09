module Part7.Parser where

import Control.Applicative (Alternative (..))
import Util (notImplementedYet)

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f (Parser a) = Parser $ \inp ->
    case a inp of
      Left err -> Left err
      Right (end, out) -> Right (end, f out)

instance Applicative Parser where
  pure a = Parser $ \inp -> Right (inp, a)
  (<*>) (Parser f) (Parser b) = Parser $ \input -> do
    (end, output) <- f input
    (end', output') <- b end
    pure (end', output output')

instance Alternative Parser where
  (<|>) x y = Parser $ \s -> either (const $ runParser y s) Right $ runParser x s
  empty = Parser $ \_ -> Left "Empty input"

instance Monad Parser where
  (>>=) (Parser a) f = Parser $ \input -> do
    (end, out) <- a input
    runParser (f out) end

instance MonadFail Parser where
  fail err = Parser $ \_ -> Left err

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \input -> case input of
  "" -> Right ("", ())
  _ -> Left "EOF expected"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = Parser $ \input -> case input of
  (x : t) | x == c -> Right (t, ())
  _ -> Left $ "Expected " ++ [c]

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \input -> case input of
  (h : t) -> Right (t, h)
  _ -> Left $ "Expected symbol"

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP "" = pure ()
stringP (c : cs) = (\_ -> \_ -> ()) <$> charP c <*> stringP cs

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = sepBy1 p sepP <|> pure []

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = (:) <$> p <*> many (sepP *> p)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def (Parser p) = Parser $ \input -> case p input of
  Left _ -> Right (input, def)
  Right (end, res) -> Right (end, res)

-- | Пытается прочитать символ, удовлетворяющий предикату
sat :: (Char -> Bool) -> Parser Char
sat p = do
  ch <- anyCharP
  if p ch then pure ch else fail "Expected symbol to satisfy predicate"
