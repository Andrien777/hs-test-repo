module Part7.Lang where

import Control.Applicative (Alternative (..))
import Data.Char (isAlpha, isAlphaNum, isDigit)
import Part7.Parser

data Lang
  = LProgram [Lang]
  | LList [Lang]
  | LNumber Integer
  | LBool Bool
  | LSymbol String
  | LString String
  deriving (Eq, Show)

oneOf :: String -> Parser Char
oneOf s = sat (`elem` s)

notFollowedBy :: Parser a -> Parser ()
notFollowedBy (Parser p) = Parser $ \input -> case p input of
  Left _ -> Right (input, ())
  Right _ -> Left "Unexpected character"

isSymbolStart :: Char -> Bool
isSymbolStart c = isAlpha c || c `elem` "+-*/<>=!?_&%:.$"

isSymbolChar :: Char -> Bool
isSymbolChar c = isAlphaNum c || c `elem` "+-*/<>=!?_&%:.$"

ignored :: Parser ()
ignored = (oneOf " \n\t\r" *> pure ()) <|> (charP ';' *> many (sat (/= '\n')) *> pure ())

ws :: Parser ()
ws = many ignored *> pure ()

digit :: Parser Char
digit = sat isDigit

sign :: Parser Integer
sign = (charP '-' *> pure (-1)) <|> (charP '+' *> pure 1)

number :: Parser Lang
number = do
  sgn <- optional 1 sign
  nbr <- some digit
  notFollowedBy (sat isSymbolChar)
  pure $ LNumber (sgn * read nbr)

bool :: Parser Lang
bool = (charP 't' *> notFollowedBy (sat isSymbolChar) *> pure (LBool True)) <|> (stringP "nil" *> notFollowedBy (sat isSymbolChar) *> pure (LBool False))

symbol :: Parser Lang
symbol = LSymbol <$> ((:) <$> sat isSymbolStart <*> many (sat isSymbolChar))

escapedChar :: Parser Char
escapedChar = (charP 'n' *> pure '\n') <|> (charP 't' *> pure '\t') <|> (charP 'r' *> pure '\r') <|> (charP '"' *> pure '"') <|> (charP '\\' *> pure '\\')

string :: Parser Lang
string = LString <$> (charP '"' *> many ((charP '\\' *> escapedChar) <|> (sat (\c -> c /= '"' && c /= '\\' && c /= '\n'))) <* charP '"')

expr :: Parser Lang
expr = list <|> quote <|> string <|> bool <|> number <|> symbol

list :: Parser Lang
list = LList <$> (charP '(' *> ws *> many (expr <* ws) <* charP ')')

quote :: Parser Lang
quote = charP '\'' *> ((\x -> LList [LSymbol "quote", x]) <$> (ws *> expr))

program :: Parser Lang
program = LProgram <$> many (expr <* ws)

parse :: String -> Either String Lang
parse s = case runParser (ws *> program <* ws <* eofP) s of
  Left err -> Left err
  Right (_, p) -> Right p
