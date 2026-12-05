{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}

module Control.Applicative.CombinatorsSpec (spec) where

import Data.Char (isLetter)
import Data.List (elemIndex, isPrefixOf)
import Test.Hspec

import Control.Applicative.Combinators
import SampleParser
import qualified Test.Combinators as T
import Test.Utils

spec :: Spec
spec = do
  T.combinatorsSpec
    T.Combinators
      { count,
        count',
        endBy,
        endBy1,
        many,
        manyTill,
        manyTill_,
        some,
        someTill,
        someTill_,
        sepBy,
        sepBy1,
        sepEndBy,
        sepEndBy1,
        skipMany,
        skipSome,
        skipCount,
        skipManyTill,
        skipSomeTill
      }

  describe "between" $
    it "works" . forEach (strings "ab" 2) $ \pre ->
      forEach "ab" $ \c -> forEach [0 .. 2] $ \n ->
        forEach (strings "ab" 2) $ \post -> do
          let p = between (string pre) (string post) (many (char c))
              b = length (takeWhile (== c) post)
              z = replicate n c
          parse p (pre ++ z ++ post)
            `shouldBe` if b > 0
              then Left (err (length pre + n + b) [Tokens [c], Tokens post])
              else Right z

  describe "choice" $
    it "works" . forEach (strings "abc" 3) $ \cs ->
      forEach "abcd" $ \c ->
        parse (choice (zipWith (<$) [0 :: Int ..] (char <$> cs))) [c]
          `shouldBe` case elemIndex c cs of
            Just i -> Right i
            Nothing -> Left (err 0 (Tokens . pure <$> cs))

  describe "eitherP" $
    it "works" . forEach "ab1" $ \c ->
      parse (eitherP (char 'a') letter) [c]
        `shouldBe` if
          | c == 'a' -> Right (Left c)
          | isLetter c -> Right (Right c)
          | otherwise -> Left (err 0 [Tokens "a", Label "letter"])

  describe "option" $ do
    it "works" . forEach (strings "ab" 2) $ \t ->
      forEach (strings "ab" 3) $ \s ->
        runParser (option "x" (string t)) s
          `shouldBe` Right
            ( if t `isPrefixOf` s
                then (t, drop (length t) s)
                else ("x", s)
            )
    it "fails when the parser fails after consuming input" $
      parse (option 'x' (char 'a' *> char 'b')) "ac"
        `shouldBe` Left (err 1 [Tokens "b"])
