module Part7.Tests where

import Control.Applicative (empty, (<|>))
import Data.Char (isDigit, toUpper)
import Data.Either (isLeft)
import Part7.Lang
import Part7.Parser
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

-- Parser does not have Eq/Show instances, so compare runParser results.
assertParse :: (Eq a, Show a) => Parser a -> String -> Either String (String, a) -> Assertion
assertParse p s expected = runParser p s @?= expected

assertParseFails :: Parser a -> String -> Assertion
assertParseFails p s = assertBool "Expected parse failure" (isLeft (runParser p s))

prop_functor_identity s = runParser (fmap id anyCharP) s == runParser anyCharP s

prop_functor_composition s =
  runParser (fmap (f . g) anyCharP) s == runParser (fmap f (fmap g anyCharP)) s
  where
    f c = [c, c]
    g = toUpper

unit_functor = do
  assertParse (fmap (+ 1) (pure 41 :: Parser Int)) "rest" (Right ("rest", 42))
  assertParse (fmap (+ 1) (charP 'a' *> pure 41)) "abc" (Right ("bc", 42))
  assertParseFails (fmap (+ 1) (charP 'a' *> pure (0 :: Int))) "bc"

prop_applicative_identity s = runParser (pure id <*> anyCharP) s == runParser anyCharP s

prop_applicative_composition s =
  runParser (pure (.) <*> u <*> v <*> w) s == runParser (u <*> (v <*> w)) s
  where
    u = charP 'a' *> pure (+ 1) :: Parser (Int -> Int)
    v = charP 'b' *> pure (* 2) :: Parser (Int -> Int)
    w = charP 'c' *> pure 10 :: Parser Int

prop_applicative_homomorphism x s =
  runParser (pure (+ 1) <*> pure x) s == runParser (pure ((+ 1) x)) s
  where
    types = (x :: Int)

prop_applicative_interchange s =
  runParser (u <*> pure 5) s == runParser (pure ($ 5) <*> u) s
  where
    u = charP 'a' *> pure (+ 1) :: Parser (Int -> Int)

unit_applicative = do
  assertParse (pure 7 :: Parser Int) "abc" (Right ("abc", 7))
  assertParse ((,) <$> anyCharP <*> anyCharP) "abc" (Right ("c", ('a', 'b')))
  assertParse (charP 'a' *> charP 'b' *> pure "ab") "abcd" (Right ("cd", "ab"))

prop_monad_left_identity x s = runParser (pure x >>= k) s == runParser (k x) s
  where
    k n = charP 'a' *> pure (n + 1)
    types = (x :: Int)

prop_monad_right_identity s =
  runParser (u >>= pure) s == runParser u s
  where
    u = charP 'a' *> pure 1 :: Parser Int

prop_monad_associativity s =
  runParser ((u >>= k) >>= h) s == runParser (u >>= \x -> k x >>= h) s
  where
    u = charP 'a' *> pure 1 :: Parser Int
    k x = charP 'b' *> pure (x * 2)
    h x = charP 'c' *> pure (x + 3)

unit_monad = do
  assertParse (anyCharP >>= \c -> pure (toUpper c)) "ab" (Right ("b", 'A'))
  assertParse
    ( do
        c <- anyCharP
        charP c
        pure c
    )
    "aab"
    (Right ("b", 'a'))
  assertParseFails
    ( do
        'a' <- anyCharP
        pure ()
    )
    "xyz"

unit_monadFail = do
  assertParse (fail "boom" :: Parser Int) "abc" (Left "boom")
  assertParse (fail "boom" >>= \x -> pure (x :: Int)) "abc" (Left "boom")
  assertParseFails
    ( do
        'a' <- anyCharP
        pure ()
    )
    "xyz"

prop_alternative_left_identity s = runParser (empty <|> p) s == runParser p s
  where
    p = anyCharP :: Parser Char

prop_alternative_right_identity s = runParser (p <|> empty) s == runParser p s
  where
    p = anyCharP <|> pure 'z' :: Parser Char

prop_alternative_associativity s =
  runParser ((p <|> q) <|> r) s == runParser (p <|> (q <|> r)) s
  where
    p = charP 'a' *> pure 1 :: Parser Int
    q = charP 'b' *> pure 2 :: Parser Int
    r = charP 'c' *> pure 3 :: Parser Int

prop_alternative_distributivity s =
  runParser (fmap (+ 10) (p <|> q)) s == runParser (fmap (+ 10) p <|> fmap (+ 10) q) s
  where
    p = charP 'a' *> pure 1 :: Parser Int
    q = charP 'b' *> pure 2 :: Parser Int

unit_alternative = do
  assertParse (empty :: Parser ()) "abc" (Left "Empty input")
  assertParse (charP 'a' <|> charP 'b') "acd" (Right ("cd", ()))
  assertParse (charP 'a' <|> charP 'b') "bcd" (Right ("cd", ()))
  assertParse (charP 'a' <|> charP 'b') "cd" (Left "Expected b")

unit_eofP = do
  assertParse eofP "" (Right ("", ()))
  assertParse eofP "x" (Left "EOF expected")
  assertParse eofP " " (Left "EOF expected")

unit_charP = do
  assertParse (charP 'a') "abc" (Right ("bc", ()))
  assertParse (charP 'a') "a" (Right ("", ()))
  assertParse (charP 'a') "" (Left "Expected a")
  assertParse (charP 'a') "b" (Left "Expected a")

unit_anyCharP = do
  assertParse anyCharP "abc" (Right ("bc", 'a'))
  assertParse anyCharP "a" (Right ("", 'a'))
  assertParse anyCharP "" (Left "Expected symbol")

unit_sat = do
  assertParse (sat isDigit) "1a" (Right ("a", '1'))
  assertParse (sat isDigit) "a" (Left "Expected symbol to satisfy predicate")
  assertParseFails (sat isDigit) ""

unit_stringP = do
  assertParse (stringP "") "abc" (Right ("abc", ()))
  assertParse (stringP "abc") "abcdef" (Right ("def", ()))
  assertParse (stringP "abc") "abc" (Right ("", ()))
  assertParse (stringP "abc") "ab" (Left "Expected c")
  assertParse (stringP "abc") "abx" (Left "Expected c")
  assertParse (stringP "abc") "xbc" (Left "Expected a")

unit_sepBy = do
  assertParse (sepBy xP (charP ',')) "" (Right ("", ""))
  assertParse (sepBy xP (charP ',')) "x" (Right ("", "x"))
  assertParse (sepBy xP (charP ',')) "x,x,x" (Right ("", "xxx"))
  assertParse (sepBy xP (charP ',')) "x," (Right (",", "x"))
  assertParse (sepBy xP (charP ',')) ",x" (Right (",x", ""))
  assertParse (sepBy xP (charP ',')) "x,,x" (Right (",,x", "x"))
  assertParse (sepBy xP (charP ',')) "xx" (Right ("x", "x"))
  where
    xP = charP 'x' *> pure 'x'

unit_sepBy1 = do
  assertParse (sepBy1 xP (charP ',')) "x" (Right ("", "x"))
  assertParse (sepBy1 xP (charP ',')) "x,x,x" (Right ("", "xxx"))
  assertParse (sepBy1 xP (charP ',')) "x," (Right (",", "x"))
  assertParse (sepBy1 xP (charP ',')) "" (Left "Expected x")
  assertParse (sepBy1 xP (charP ',')) ",x" (Left "Expected x")
  where
    xP = charP 'x' *> pure 'x'

unit_optional = do
  assertParse (optional 'z' anyCharP) "abc" (Right ("bc", 'a'))
  assertParse (optional 'z' (charP 'a' *> pure 'q')) "" (Right ("", 'z'))
  assertParse (optional 'z' (charP 'a' *> pure 'q')) "bc" (Right ("bc", 'z'))

-- LISP

assertParseLang :: String -> Lang -> Assertion
assertParseLang input expected = parse input @?= Right expected

assertParseLangFails :: String -> Assertion
assertParseLangFails input = assertBool "Expected parse failure" (isLeft (parse input))

unit_parseEmpty = do
  assertParseLang "" (LProgram [])
  assertParseLang "   \n\t " (LProgram [])
  assertParseLang "; only a comment" (LProgram [])

unit_parseNumber = do
  assertParseLang "42" (LProgram [LNumber 42])
  assertParseLang "-42" (LProgram [LNumber (-42)])
  assertParseLang "+7" (LProgram [LNumber 7])
  assertParseLang "42 " (LProgram [LNumber 42])
  assertParseLang "1 2 3" (LProgram [LNumber 1, LNumber 2, LNumber 3])

unit_parseBool = do
  assertParseLang "t" (LProgram [LBool True])
  assertParseLang "nil" (LProgram [LBool False])
  assertParseLang "true" (LProgram [LSymbol "true"])
  assertParseLang "nilpotent" (LProgram [LSymbol "nilpotent"])

unit_parseSymbol = do
  assertParseLang "foo" (LProgram [LSymbol "foo"])
  assertParseLang "+" (LProgram [LSymbol "+"])
  assertParseLang "-" (LProgram [LSymbol "-"])
  assertParseLang "foo-bar" (LProgram [LSymbol "foo-bar"])
  assertParseLang "set!" (LProgram [LSymbol "set!"])
  assertParseLang "list->vector" (LProgram [LSymbol "list->vector"])

unit_parseString = do
  assertParseLang "\"\"" (LProgram [LString ""])
  assertParseLang "\"hello world\"" (LProgram [LString "hello world"])
  assertParseLang "\"a\\nb\"" (LProgram [LString "a\nb"])
  assertParseLang "\"a\\\"b\"" (LProgram [LString "a\"b"])
  assertParseLang "\"a\\\\b\"" (LProgram [LString "a\\b"])

unit_parseList = do
  assertParseLang "()" (LProgram [LList []])
  assertParseLang "(+ 1 2)" (LProgram [LList [LSymbol "+", LNumber 1, LNumber 2]])
  assertParseLang
    "(a (b c) ())"
    (LProgram [LList [LSymbol "a", LList [LSymbol "b", LSymbol "c"], LList []]])
  assertParseLang "(1 ; two\n 3)" (LProgram [LList [LNumber 1, LNumber 3]])

unit_parseQuote = do
  assertParseLang "'x" (LProgram [LList [LSymbol "quote", LSymbol "x"]])
  assertParseLang "' x" (LProgram [LList [LSymbol "quote", LSymbol "x"]])
  assertParseLang
    "(a 'b)"
    (LProgram [LList [LSymbol "a", LList [LSymbol "quote", LSymbol "b"]]])

unit_parseComment = do
  assertParseLang "; hi\n42" (LProgram [LNumber 42])
  assertParseLang "42 ; trailing" (LProgram [LNumber 42])
  assertParseLang "42;trailing" (LProgram [LNumber 42])

unit_parseProgram = do
  assertParseLang "1 2" (LProgram [LNumber 1, LNumber 2])
  assertParseLang "(a) (b)" (LProgram [LList [LSymbol "a"], LList [LSymbol "b"]])

unit_parseFailure = do
  assertParseLangFails "(+ 1"
  assertParseLangFails ")"
  assertParseLangFails "1 2 )"
  assertParseLangFails "\"abc"
  assertParseLangFails "\"a\\q\""
  assertParseLangFails "123abc"
