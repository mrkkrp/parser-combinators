-- |
-- Module      :  Test.Parser
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- A minimal parser to test the combinators with. Like Megaparsec, it
-- commits to a branch as soon as the branch consumes input and reports the
-- items that were expected at the offset of failure.
module Test.Parser
  ( -- * Parser
    Parser,
    ParseError (..),
    Item (..),
    runParser,
    parse,

    -- * Primitives
    char,
    letter,
    digit,
    string,
    eof,

    -- * Helpers
    err,
    strings,
    forEach,
    agree,
  )
where

import Control.Applicative
import Control.Monad
import Data.Char (isDigit, isLetter)
import Data.List (stripPrefix)
import Data.Set (Set)
import qualified Data.Set as E
import Test.QuickCheck

----------------------------------------------------------------------------
-- Parser

-- | A parser of 'String's.
newtype Parser a = Parser{unParser :: State -> Reply a}

-- | Unconsumed input and its offset.
data State = State String Int

-- | Whether input was consumed and the outcome.
data Reply a = Reply Bool (Outcome a)

-- | Success, along with the items that were expected at the offset where
-- the parser stopped, or failure.
data Outcome a = Ok (Set Item) a State | Error ParseError

-- | The offset of failure and the items that were expected there.
data ParseError = ParseError Int (Set Item)
  deriving (Eq, Show)

-- | The error at the greater offset wins, the expected items of errors at
-- the same offset are merged.
instance Semigroup ParseError where
  e@(ParseError o es) <> e'@(ParseError o' es') =
    case compare o o' of
      LT -> e'
      EQ -> ParseError o (E.union es es')
      GT -> e

-- | An expected item.
data Item
  = -- | Sequence of characters
    Tokens String
  | -- | Class of characters
    Label String
  | -- | End of input
    EndOfInput
  deriving (Eq, Ord, Show)

instance Functor Parser where
  fmap = liftM

instance Applicative Parser where
  pure x = Parser $ \s -> Reply False (Ok E.empty x s)
  (<*>) = ap

instance Monad Parser where
  p >>= f = Parser $ \s ->
    case unParser p s of
      Reply c (Error e) -> Reply c (Error e)
      Reply c (Ok es x s') ->
        case unParser (f x) s' of
          Reply False (Ok es' y s'') -> Reply c (Ok (E.union es es') y s'')
          Reply False (Error (ParseError o es')) ->
            Reply c (Error (ParseError o (E.union es es')))
          r -> r

instance Alternative Parser where
  empty = Parser $ \(State _ o) ->
    Reply False (Error (ParseError o E.empty))
  p <|> q = Parser $ \s ->
    case unParser p s of
      Reply False (Error e@(ParseError _ es)) ->
        case unParser q s of
          Reply False (Ok es' x s') ->
            Reply False (Ok (E.union es es') x s')
          Reply c (Error e') -> Reply c (Error (e <> e'))
          r -> r
      r -> r

instance MonadPlus Parser

-- | Run a parser, returning its result and the unconsumed input.
runParser :: Parser a -> String -> Either ParseError (a, String)
runParser p input =
  case unParser p (State input 0) of
    Reply _ (Ok _ x (State rest _)) -> Right (x, rest)
    Reply _ (Error e) -> Left e

-- | Run a parser that must consume the entire input.
parse :: Parser a -> String -> Either ParseError a
parse p = fmap fst . runParser (p <* eof)

----------------------------------------------------------------------------
-- Primitives

-- | Parse the given character.
char :: Char -> Parser Char
char x = token (Tokens [x]) (== x)

-- | Parse a letter.
letter :: Parser Char
letter = token (Label "letter") isLetter

-- | Parse a digit.
digit :: Parser Char
digit = token (Label "digit") isDigit

-- | Parse the given string, consuming nothing on failure.
string :: String -> Parser String
string t = Parser $ \(State input o) ->
  case stripPrefix t input of
    Nothing -> Reply False (Error (ParseError o (E.singleton (Tokens t))))
    Just rest ->
      Reply (not (null t)) (Ok E.empty t (State rest (o + length t)))

-- | Succeed at the end of input.
eof :: Parser ()
eof = Parser $ \s@(State input o) ->
  Reply False $
    if null input
      then Ok E.empty () s
      else Error (ParseError o (E.singleton EndOfInput))

-- | Parse a character satisfying the predicate, otherwise expect the item.
token :: Item -> (Char -> Bool) -> Parser Char
token i f = Parser $ \(State input o) ->
  case input of
    x : xs | f x -> Reply True (Ok E.empty x (State xs (o + 1)))
    _ -> Reply False (Error (ParseError o (E.singleton i)))

----------------------------------------------------------------------------
-- Helpers

-- | Construct a 'ParseError'.
err :: Int -> [Item] -> ParseError
err o = ParseError o . E.fromList

-- | All strings over the alphabet up to the given length.
strings :: [Char] -> Int -> [String]
strings alphabet n = [0 .. n] >>= (`replicateM` alphabet)

-- | Check the property for every value, reporting the first failing one.
forEach :: (Show a, Testable prop) => [a] -> (a -> prop) -> Property
forEach xs f = once . conjoin $ [counterexample (show x) (f x) | x <- xs]

-- | Check that the parsers behave identically on the inputs.
agree :: (Eq a, Show a) => [String] -> Parser a -> Parser a -> Property
agree inputs p q = forEach inputs $ \s -> runParser p s === runParser q s
