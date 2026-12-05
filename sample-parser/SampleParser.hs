{-# LANGUAGE RankNTypes #-}

-- |
-- Module      :  SampleParser
-- Copyright   :  © 2026–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- A parser in continuation-passing style, like Megaparsec's @ParsecT@,
-- that the tests and the benchmarks run the combinators with. It commits
-- to a branch as soon as the branch consumes input and reports the items
-- that were expected at the offset of failure.
module SampleParser
  ( -- * Parser
    Parser,
    ParseError (..),
    Item (..),
    runParser,
    parse,

    -- * Primitives
    anyChar,
    char,
    letter,
    digit,
    string,
    eof,
  )
where

import Control.Applicative
import Control.DeepSeq
import Control.Monad
import Data.Char (isDigit, isLetter)
import Data.List (stripPrefix)
import Data.Set (Set)
import qualified Data.Set as E

----------------------------------------------------------------------------
-- Parser

-- | A parser of 'String's.
newtype Parser a = Parser
  { unParser ::
      forall b.
      State ->
      (a -> State -> Set Item -> b) ->
      (ParseError -> b) ->
      (a -> State -> Set Item -> b) ->
      (ParseError -> b) ->
      b
  }

-- | Unconsumed input and its offset.
data State = State String {-# UNPACK #-} !Int

-- | The offset of failure and the items that were expected there.
data ParseError = ParseError {-# UNPACK #-} !Int (Set Item)
  deriving (Eq, Show)

instance NFData ParseError where
  rnf (ParseError _ es) = rnf es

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

instance NFData Item where
  rnf (Tokens t) = rnf t
  rnf (Label l) = rnf l
  rnf EndOfInput = ()

instance Functor Parser where
  fmap f p = Parser $ \s cok cerr eok eerr ->
    unParser p s (cok . f) cerr (eok . f) eerr
  {-# INLINE fmap #-}

instance Applicative Parser where
  pure x = Parser $ \s _ _ eok _ -> eok x s E.empty
  {-# INLINE pure #-}
  m <*> k = m >>= \f -> f <$> k
  {-# INLINE (<*>) #-}
  p *> q = p >>= const q
  {-# INLINE (*>) #-}
  p <* q = do x <- p; void q; return x
  {-# INLINE (<*) #-}

instance Monad Parser where
  m >>= k = Parser $ \s cok cerr eok eerr ->
    let mcok x s' hs =
          unParser (k x) s' cok cerr (accHints hs cok) (withHints hs cerr)
        meok x s' hs =
          unParser (k x) s' cok cerr (accHints hs eok) (withHints hs eerr)
     in unParser m s mcok cerr meok eerr
  {-# INLINE (>>=) #-}

instance Alternative Parser where
  empty = Parser $ \(State _ o) _ _ _ eerr -> eerr (ParseError o E.empty)
  {-# INLINE empty #-}
  m <|> n = Parser $ \s cok cerr eok eerr ->
    let meerr err@(ParseError _ es) =
          let ncerr err' = cerr (err' <> err)
              neok x s' hs = eok x s' (E.union es hs)
              neerr err' = eerr (err' <> err)
           in unParser n s cok ncerr neok neerr
     in unParser m s cok cerr eok meerr
  {-# INLINE (<|>) #-}

instance MonadPlus Parser

-- | Add the hints to those of a success.
accHints ::
  Set Item ->
  (a -> State -> Set Item -> b) ->
  a ->
  State ->
  Set Item ->
  b
accHints hs c x s hs' = c x s (E.union hs hs')
{-# INLINE accHints #-}

-- | Add the hints to the expected items of a failure.
withHints :: Set Item -> (ParseError -> b) -> ParseError -> b
withHints hs c (ParseError o es) = c (ParseError o (E.union hs es))
{-# INLINE withHints #-}

-- | Run a parser, returning its result and the unconsumed input.
runParser :: Parser a -> String -> Either ParseError (a, String)
runParser p input = unParser p (State input 0) done Left done Left
  where
    done x (State rest _) _ = Right (x, rest)

-- | Run a parser that must consume the entire input.
parse :: Parser a -> String -> Either ParseError a
parse p = fmap fst . runParser (p <* eof)

----------------------------------------------------------------------------
-- Primitives

-- | Parse any character.
anyChar :: Parser Char
anyChar = token (Label "character") (const True)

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
string t = Parser $ \(State input o) cok _ eok eerr ->
  case stripPrefix t input of
    Nothing -> eerr (ParseError o (E.singleton (Tokens t)))
    Just rest
      | null t -> eok t (State rest o) E.empty
      | otherwise -> cok t (State rest (o + length t)) E.empty
{-# INLINE string #-}

-- | Succeed at the end of input.
eof :: Parser ()
eof = Parser $ \s@(State input o) _ _ eok eerr ->
  if null input
    then eok () s E.empty
    else eerr (ParseError o (E.singleton EndOfInput))
{-# INLINE eof #-}

-- | Parse a character satisfying the predicate, otherwise expect the item.
token :: Item -> (Char -> Bool) -> Parser Char
token i f = Parser $ \(State input o) cok _ _ eerr ->
  case input of
    x : xs | f x -> cok x (State xs (o + 1)) E.empty
    _ -> eerr (ParseError o (E.singleton i))
{-# INLINE token #-}
