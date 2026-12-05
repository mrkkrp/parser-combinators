-- | Helpers shared by the benchmarks.
module Bench.Utils
  ( -- * Benchmarks
    accepting,

    -- * Inputs
    n,
    as,
    asDot,
    asDots,
    asCommas,
    asCommasEnded,
    asBees,
    abab,
    dots,
    parenthesized,
    letters,
  )
where

import Control.DeepSeq
import Data.List (intercalate)
import Lynceus

import Bench.Parser

-- | Measure a parser that consumes the whole input.
accepting ::
  NFData a =>
  -- | Name of the benchmark
  String ->
  -- | Parser to measure
  Parser a ->
  -- | Input
  String ->
  Bench
accepting name p = bench name . nf run
  where
    run s =
      case runParser p s of
        Left _ -> error (name <> ": the parser fails")
        Right x -> x

-- | The number of tokens that the benchmarks of combinators parse.
n :: Int
n = 10000

-- | “a” repeated 'n' times.
as :: String
as = replicate n 'a'

-- | 'as' followed by a dot.
asDot :: String
asDot = as ++ "."

-- | “a” followed by a dot, repeated.
asDots :: String
asDots = concat (replicate (n `quot` 2) "a.")

-- | “a”s separated by commas.
asCommas :: String
asCommas = intercalate "," (replicate (n `quot` 2) "a")

-- | “a”s separated and ended by commas.
asCommasEnded :: String
asCommasEnded = asCommas ++ ","

-- | “a” followed by two “b”s, repeated.
asBees :: String
asBees = concat (replicate (n `quot` 3) "abb")

-- | “a” and “b” alternating.
abab :: String
abab = take n (cycle "ab")

-- | Dot repeated 'n' times.
dots :: String
dots = replicate n '.'

-- | “a” in parentheses, repeated.
parenthesized :: String
parenthesized = concat (replicate (n `quot` 3) "(a)")

-- | The letters from “a” to “j”, repeated.
letters :: String
letters = take n (cycle ['a' .. 'j'])
