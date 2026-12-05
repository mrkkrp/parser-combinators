{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      :  Test.Combinators
-- Copyright   :  © 2017–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- The spec of the combinators that both "Control.Applicative.Combinators"
-- and "Control.Monad.Combinators" define.
module Test.Combinators
  ( Combinators (..),
    combinatorsSpec,
  )
where

import Data.List (intersperse)
import Data.Maybe (maybeToList)
import Test.Hspec

import Test.Parser

-- | Implementations of the combinators.
data Combinators = Combinators
  { count :: forall a. Int -> Parser a -> Parser [a],
    count' :: forall a. Int -> Int -> Parser a -> Parser [a],
    endBy :: forall a sep. Parser a -> Parser sep -> Parser [a],
    endBy1 :: forall a sep. Parser a -> Parser sep -> Parser [a],
    many :: forall a. Parser a -> Parser [a],
    manyTill :: forall a end. Parser a -> Parser end -> Parser [a],
    manyTill_ :: forall a end. Parser a -> Parser end -> Parser ([a], end),
    some :: forall a. Parser a -> Parser [a],
    someTill :: forall a end. Parser a -> Parser end -> Parser [a],
    someTill_ :: forall a end. Parser a -> Parser end -> Parser ([a], end),
    sepBy :: forall a sep. Parser a -> Parser sep -> Parser [a],
    sepBy1 :: forall a sep. Parser a -> Parser sep -> Parser [a],
    sepEndBy :: forall a sep. Parser a -> Parser sep -> Parser [a],
    sepEndBy1 :: forall a sep. Parser a -> Parser sep -> Parser [a],
    skipMany :: forall a. Parser a -> Parser (),
    skipSome :: forall a. Parser a -> Parser (),
    skipCount :: forall a. Int -> Parser a -> Parser (),
    skipManyTill :: forall a end. Parser a -> Parser end -> Parser end,
    skipSomeTill :: forall a end. Parser a -> Parser end -> Parser end
  }

-- | The spec that the implementations of the combinators must satisfy.
combinatorsSpec :: Combinators -> Spec
combinatorsSpec Combinators{..} = do
  describe "count" $ do
    it "works" . forEach [-1 .. 4] $ \n ->
      forEach [0 .. 5] $ \x -> forEach [False, True] $ \y -> do
        let p = count n (char 'x')
            s = replicate x 'x' ++ ['y' | y]
            n' = max 0 n
        parse p s
          `shouldBe` if
            | x < n' -> Left (err x [Tokens "x"])
            | x == n' && not y -> Right s
            | otherwise -> Left (err n' [EndOfInput])
    rightOrder (count 3 letter) "abc" "abc"

  describe "count'" $ do
    it "works" . forEach [-1 .. 4] $ \m -> forEach [-1 .. 4] $ \n ->
      forEach [0 .. 5] $ \x -> forEach [False, True] $ \y -> do
        let p = count' m n (char 'x')
            s = replicate x 'x' ++ ['y' | y]
        parse p s
          `shouldBe` if
            | n <= 0 || m > n ->
                if null s
                  then Right ""
                  else Left (err 0 [EndOfInput])
            | x < m -> Left (err x [Tokens "x"])
            | x < n ->
                if y
                  then Left (err x [Tokens "x", EndOfInput])
                  else Right s
            | x == n && not y -> Right s
            | otherwise -> Left (err n [EndOfInput])
    rightOrder (count' 1 3 letter) "abc" "abc"

  describe "endBy" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach endChars $ \c -> do
      let p = endBy (char 'a') (char '-')
          as = intersperse '-' (replicate n 'a')
      parse p (as ++ maybeToList c)
        `shouldBe` case (n, c) of
          (0, Nothing) -> Right ""
          (0, Just 'a') -> Left (err 1 [Tokens "-"])
          (0, _) -> Left (err 0 [Tokens "a", EndOfInput])
          (_, Just '-') -> Right (replicate n 'a')
          _ -> Left (err (length as) [Tokens "-"])
    rightOrder (endBy letter (char ',')) "a,b,c," "abc"

  describe "endBy1" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach endChars $ \c -> do
      let p = endBy1 (char 'a') (char '-')
          as = intersperse '-' (replicate n 'a')
      parse p (as ++ maybeToList c)
        `shouldBe` case (n, c) of
          (0, Just 'a') -> Left (err 1 [Tokens "-"])
          (0, _) -> Left (err 0 [Tokens "a"])
          (_, Just '-') -> Right (replicate n 'a')
          _ -> Left (err (length as) [Tokens "-"])
    rightOrder (endBy1 letter (char ',')) "a,b,c," "abc"

  describe "many" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach [False, True] $ \y -> do
      let p = many (char 'a')
          s = replicate n 'a' ++ ['y' | y]
      parse p s
        `shouldBe` if y
          then Left (err n [Tokens "a", EndOfInput])
          else Right s
    rightOrder (many letter) "abc" "abc"

  describe "manyTill" $ do
    it "works" . forEach [0 .. 3] $ \a ->
      forEach [0 .. 3] $ \b -> forEach [0 .. 3] $ \c -> do
        let p = (,) <$> manyTill letter (char 'c') <*> many letter
            s = abcRow a b c
            (pre, post) = break (== 'c') s
        parse p s
          `shouldBe` if c == 0
            then Left (err (a + b) [Tokens "c", Label "letter"])
            else
              Right (pre, drop 1 post)
    rightOrder (manyTill letter (char 'd')) "abcd" "abc"

  describe "manyTill_" $ do
    it "works" . forEach [0 .. 3] $ \a ->
      forEach [0 .. 3] $ \b -> forEach [0 .. 3] $ \c -> do
        let p = (,) <$> manyTill_ letter (char 'c') <*> many letter
            s = abcRow a b c
            (pre, post) = break (== 'c') s
        parse p s
          `shouldBe` if c == 0
            then Left (err (a + b) [Tokens "c", Label "letter"])
            else
              Right ((pre, 'c'), drop 1 post)
    rightOrder (fst <$> manyTill_ letter (char 'd')) "abcd" "abc"

  describe "some" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach [False, True] $ \y -> do
      let p = some (char 'a')
          s = replicate n 'a' ++ ['y' | y]
      parse p s
        `shouldBe` if
          | n == 0 -> Left (err 0 [Tokens "a"])
          | y -> Left (err n [Tokens "a", EndOfInput])
          | otherwise -> Right s
    rightOrder (some letter) "abc" "abc"

  describe "someTill" $ do
    it "works" . forEach [0 .. 3] $ \a ->
      forEach [0 .. 3] $ \b -> forEach [0 .. 3] $ \c -> do
        let p = (,) <$> someTill letter (char 'c') <*> many letter
            s = abcRow a b c
            (pre, post) = break (== 'c') s
        parse p s
          `shouldBe` if
            | null s -> Left (err 0 [Label "letter"])
            | c == 0 -> Left (err (a + b) [Tokens "c", Label "letter"])
            | s == "c" -> Left (err 1 [Tokens "c", Label "letter"])
            | a + b == 0 -> Right ("c", drop 2 s)
            | otherwise ->
                Right (pre, drop 1 post)
    rightOrder (someTill letter (char 'd')) "abcd" "abc"

  describe "someTill_" $ do
    it "works" . forEach [0 .. 3] $ \a ->
      forEach [0 .. 3] $ \b -> forEach [0 .. 3] $ \c -> do
        let p = (,) <$> someTill_ letter (char 'c') <*> many letter
            s = abcRow a b c
            (pre, post) = break (== 'c') s
        parse p s
          `shouldBe` if
            | null s -> Left (err 0 [Label "letter"])
            | c == 0 -> Left (err (a + b) [Tokens "c", Label "letter"])
            | s == "c" -> Left (err 1 [Tokens "c", Label "letter"])
            | a + b == 0 -> Right (("c", 'c'), drop 2 s)
            | otherwise ->
                Right ((pre, 'c'), drop 1 post)
    rightOrder (fst <$> someTill_ letter (char 'd')) "abcd" "abc"

  describe "sepBy" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach endChars $ \c -> do
      let p = sepBy (char 'a') (char '-')
          as = intersperse '-' (replicate n 'a')
          s = as ++ maybeToList c
      parse p s
        `shouldBe` case (n, c) of
          (_, Nothing) -> Right (replicate n 'a')
          (0, Just 'a') -> Right "a"
          (0, _) -> Left (err 0 [Tokens "a", EndOfInput])
          (_, Just '-') -> Left (err (length s) [Tokens "a"])
          _ -> Left (err (length as) [Tokens "-", EndOfInput])
    rightOrder (sepBy letter (char ',')) "a,b,c" "abc"

  describe "sepBy1" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach endChars $ \c -> do
      let p = sepBy1 (char 'a') (char '-')
          as = intersperse '-' (replicate n 'a')
          s = as ++ maybeToList c
      parse p s
        `shouldBe` case (n, c) of
          (0, Just 'a') -> Right "a"
          (0, _) -> Left (err 0 [Tokens "a"])
          (_, Nothing) -> Right (replicate n 'a')
          (_, Just '-') -> Left (err (length s) [Tokens "a"])
          _ -> Left (err (length as) [Tokens "-", EndOfInput])
    rightOrder (sepBy1 letter (char ',')) "a,b,c" "abc"

  describe "sepEndBy" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach endChars $ \c -> do
      let p = sepEndBy (char 'a') (char '-')
          as = intersperse '-' (replicate n 'a')
      parse p (as ++ maybeToList c)
        `shouldBe` case (n, c) of
          (_, Nothing) -> Right (replicate n 'a')
          (0, Just 'a') -> Right "a"
          (0, _) -> Left (err 0 [Tokens "a", EndOfInput])
          (_, Just '-') -> Right (replicate n 'a')
          _ -> Left (err (length as) [Tokens "-", EndOfInput])
    rightOrder (sepEndBy letter (char ',')) "a,b,c," "abc"

  describe "sepEndBy1" $ do
    it "works" . forEach [0 .. 4] $ \n -> forEach endChars $ \c -> do
      let p = sepEndBy1 (char 'a') (char '-')
          as = intersperse '-' (replicate n 'a')
      parse p (as ++ maybeToList c)
        `shouldBe` case (n, c) of
          (0, Just 'a') -> Right "a"
          (0, _) -> Left (err 0 [Tokens "a"])
          (_, Nothing) -> Right (replicate n 'a')
          (_, Just '-') -> Right (replicate n 'a')
          _ -> Left (err (length as) [Tokens "-", EndOfInput])
    rightOrder (sepEndBy1 letter (char ',')) "a,b,c," "abc"

  describe "skipMany" $
    it "works" . forEach [0 .. 4] $ \n -> forEach [False, True] $ \y -> do
      let p = skipMany (char 'a')
          s = replicate n 'a' ++ ['y' | y]
      parse p s
        `shouldBe` if y
          then Left (err n [Tokens "a", EndOfInput])
          else Right ()

  describe "skipSome" $
    it "works" . forEach [0 .. 4] $ \n -> forEach [False, True] $ \y -> do
      let p = skipSome (char 'a')
          s = replicate n 'a' ++ ['y' | y]
      parse p s
        `shouldBe` if
          | n == 0 -> Left (err 0 [Tokens "a"])
          | y -> Left (err n [Tokens "a", EndOfInput])
          | otherwise -> Right ()

  describe "skipCount" $
    it "works" . forEach [-1 .. 4] $ \n ->
      forEach [0 .. 5] $ \x -> forEach [False, True] $ \y -> do
        let p = skipCount n (char 'x')
            s = replicate x 'x' ++ ['y' | y]
            n' = max 0 n
        parse p s
          `shouldBe` if
            | x < n' -> Left (err x [Tokens "x"])
            | x == n' && not y -> Right ()
            | otherwise -> Left (err n' [EndOfInput])

  describe "skipManyTill" $
    it "works" . forEach [0 .. 3] $ \a ->
      forEach [0 .. 3] $ \b -> forEach [0 .. 3] $ \c -> do
        let p = (,) <$> skipManyTill letter (char 'c') <*> many letter
            s = abcRow a b c
        parse p s
          `shouldBe` if c == 0
            then Left (err (a + b) [Tokens "c", Label "letter"])
            else Right ('c', replicate (c - 1) 'c')

  describe "skipSomeTill" $
    it "works" . forEach [0 .. 3] $ \a ->
      forEach [0 .. 3] $ \b -> forEach [0 .. 3] $ \c -> do
        let p = (,) <$> skipSomeTill letter (char 'c') <*> many letter
            s = abcRow a b c
        parse p s
          `shouldBe` if
            | null s -> Left (err 0 [Label "letter"])
            | c == 0 -> Left (err (a + b) [Tokens "c", Label "letter"])
            | s == "c" -> Left (err 1 [Tokens "c", Label "letter"])
            | a + b == 0 -> Right ('c', drop 2 s)
            | otherwise -> Right ('c', replicate (c - 1) 'c')

-- | Check that the parser returns the list in the right order.
rightOrder :: Parser String -> String -> String -> Spec
rightOrder p s s' =
  it "produces the list in the right order" $
    parse p s `shouldBe` Right s'

-- | @abcRow a b c@ generates a string of @a@ “a”s, @b@ “b”s, and @c@ “c”s.
abcRow :: Int -> Int -> Int -> String
abcRow a b c = replicate a 'a' ++ replicate b 'b' ++ replicate c 'c'

-- | Optional characters to follow a sequence of “a”s separated by “-”.
endChars :: [Maybe Char]
endChars = [Nothing, Just 'a', Just '-', Just 'x']
