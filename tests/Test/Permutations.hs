{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      :  Test.Permutations
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- The spec of the permutation parsers that both
-- "Control.Applicative.Permutations" and "Control.Monad.Permutations"
-- define.
module Test.Permutations
  ( Permutations (..),
    permutationsSpec,
  )
where

import qualified Control.Applicative as A
import Control.Monad
import Data.Char (toUpper)
import Data.List (intersperse, isPrefixOf)
import Test.Hspec
import Test.QuickCheck

import Test.Parser

-- | Implementations of the permutation parsers.
data Permutations f = Permutations
  { runPermutation :: forall a. f Parser a -> Parser a,
    intercalateEffect :: forall a b. Parser b -> f Parser a -> Parser a,
    toPermutation :: forall a. Parser a -> f Parser a,
    toPermutationWithDefault :: forall a. a -> Parser a -> f Parser a
  }

-- | The spec that the implementations of the permutation parsers must
-- satisfy.
permutationsSpec :: Applicative (f Parser) => Permutations f -> Spec
permutationsSpec Permutations{..} = do
  let equivalent p q =
        once $
          agree (strings "abc" 4) (runPermutation p) (runPermutation q)
            .&&. agree
              (strings "abc," 6)
              (intercalateEffect (char ',') p)
              (intercalateEffect (char ',') q)
      u = (:) <$> toPermutation (char 'a')
      v = (:) <$> toPermutationWithDefault 'y' (char 'b')
      w = pure <$> toPermutation (char 'c')
      x = u <*> (v <*> w)
  describe "Permutation" $ do
    describe "Functor instance" $ do
      it "obeys the identity law" $
        equivalent (fmap id x) x
      it "obeys the composition law" $
        equivalent
          (fmap (reverse . map toUpper) x)
          (fmap reverse (fmap (map toUpper) x))
    describe "Applicative instance" $ do
      it "obeys the identity law" $
        equivalent (pure id <*> x) x
      it "obeys the composition law" $
        equivalent (pure (.) <*> u <*> v <*> w) (u <*> (v <*> w))
      it "obeys the homomorphism law" $
        equivalent (pure reverse <*> pure "abc") (pure (reverse "abc"))
      it "obeys the interchange law" $
        equivalent (u <*> pure "z") (pure ($ "z") <*> u)
      it "defines liftA2 consistently with <*>" $
        equivalent (A.liftA2 ($) u x) (($) <$> u <*> x)
  describe "runPermutation" $ do
    it "parses components in any order" . property $ \xs s' ->
      forAll (shuffle xs) $ \ys -> do
        let p = traverse (toPermutation . char) xs
        runParser (runPermutation p) (ys ++ s') `shouldBe` Right (xs, s')
    forM_ defaultCases $ \(i, o, r) ->
      it (caseName i o r) $
        runParser (runPermutation abc) i `shouldBe` Right (o, r)
    it "tries components from left to right" $ do
      let a = toPermutationWithDefault 'x' (char 'a')
          b = toPermutationWithDefault 'y' (char 'a')
      forM_ [(,) <$> a <*> b, A.liftA2 (,) a b] $ \p -> do
        runParser (runPermutation p) "a" `shouldBe` Right (('a', 'y'), "")
        runParser (runPermutation p) "aa" `shouldBe` Right (('a', 'a'), "")
    it "fails when a component without default value is missing" $ do
      let p = (,) <$> toPermutation (char 'a') <*> toPermutation (char 'b')
      parse (runPermutation p) ""
        `shouldBe` Left (err 0 [Tokens "a", Tokens "b"])
      parse (runPermutation p) "a" `shouldBe` Left (err 1 [Tokens "b"])
      parse (runPermutation p) "bb" `shouldBe` Left (err 1 [Tokens "a"])
  describe "intercalateEffect" $ do
    it "parses components in any order" . property $ \e xs s' ->
      not (null xs) && not ([e] `isPrefixOf` s') ==>
        forAll (intersperse e <$> shuffle xs) $ \ys -> do
          let p = traverse (toPermutation . char) xs
          runParser (intercalateEffect (char e) p) (ys ++ s')
            `shouldBe` Right (xs, s')
    forM_ effectCases $ \(i, o, r) ->
      it (caseName i o r) $
        runParser (intercalateEffect (char ',') abc) i
          `shouldBe` Right (o, r)
    it "fails when a component does not follow the effect" $ do
      let p = intercalateEffect (char ',') abc
      parse p "a," `shouldBe` Left (err 2 [Tokens "b", Tokens "c"])
      parse p "a,a" `shouldBe` Left (err 2 [Tokens "b", Tokens "c"])
    it "fails when a component without default value is missing" $ do
      let p =
            intercalateEffect (char ',') $
              (,) <$> toPermutation (char 'a') <*> toPermutation (char 'b')
      parse p "a" `shouldBe` Left (err 1 [Tokens ","])
      parse p "ab" `shouldBe` Left (err 1 [Tokens ","])
  where
    abc =
      sequenceA
        [ toPermutationWithDefault 'x' (char 'a'),
          toPermutationWithDefault 'y' (char 'b'),
          toPermutationWithDefault 'z' (char 'c')
        ]

-- | Describe a test case by its input, result, and unconsumed input.
caseName :: String -> String -> String -> String
caseName i o r =
  "parses " ++ show i ++ " as " ++ show o ++ " leaving " ++ show r

-- | Inputs, results, and unconsumed inputs of @runPermutation abc@.
defaultCases :: [(String, String, String)]
defaultCases =
  [ ("abc", "abc", ""),
    ("acb", "abc", ""),
    ("bac", "abc", ""),
    ("bca", "abc", ""),
    ("cab", "abc", ""),
    ("cba", "abc", ""),
    ("aab", "ayz", "ab"),
    ("aba", "abz", "a"),
    ("baa", "abz", "a"),
    ("bba", "xbz", "ba"),
    ("bab", "abz", "b"),
    ("abb", "abz", "b"),
    ("cca", "xyc", "ca"),
    ("cac", "ayc", "c"),
    ("acc", "ayc", "c"),
    ("aaa", "ayz", "aa"),
    ("bbb", "xbz", "bb"),
    ("ccc", "xyc", "cc"),
    ("q", "xyz", "q"),
    ("", "xyz", "")
  ]

-- | Inputs, results, and unconsumed inputs of @intercalateEffect (char
-- ',') abc@.
effectCases :: [(String, String, String)]
effectCases =
  [ ("a,b,c", "abc", ""),
    ("a,c,b", "abc", ""),
    ("b,a,c", "abc", ""),
    ("b,c,a", "abc", ""),
    ("c,a,b", "abc", ""),
    ("c,b,a", "abc", ""),
    ("aab", "ayz", "ab"),
    ("a,ba", "abz", "a"),
    ("b,aa", "abz", "a"),
    ("bba", "xbz", "ba"),
    ("b,ab", "abz", "b"),
    ("a,bb", "abz", "b"),
    ("cca", "xyc", "ca"),
    ("c,ac", "ayc", "c"),
    ("a,cc", "ayc", "c"),
    ("aaa", "ayz", "aa"),
    ("bbb", "xbz", "bb"),
    ("ccc", "xyc", "cc"),
    ("!", "xyz", "!"),
    (",", "xyz", ","),
    ("", "xyz", "")
  ]
