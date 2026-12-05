module Main (main) where

import Lynceus

import qualified Bench.Applicative as Applicative
import qualified Bench.Applicative.NonEmpty as Applicative.NonEmpty
import qualified Bench.Applicative.Permutations as Applicative.Permutations
import qualified Bench.Expr as Expr
import qualified Bench.Monad as Monad
import qualified Bench.Monad.NonEmpty as Monad.NonEmpty
import qualified Bench.Monad.Permutations as Monad.Permutations

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ Applicative.benchmarks,
      Applicative.NonEmpty.benchmarks,
      Applicative.Permutations.benchmarks,
      Monad.benchmarks,
      Monad.NonEmpty.benchmarks,
      Monad.Permutations.benchmarks,
      Expr.benchmarks
    ]
