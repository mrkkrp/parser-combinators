{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

module Control.Monad.PermutationsSpec (spec) where

import Test.Hspec

import Control.Monad.Permutations
import qualified Test.Permutations as T

spec :: Spec
spec =
  T.permutationsSpec
    T.Permutations
      { runPermutation,
        intercalateEffect,
        toPermutation,
        toPermutationWithDefault
      }
