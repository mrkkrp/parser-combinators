{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

module Control.Applicative.PermutationsSpec (spec) where

import Test.Hspec

import Control.Applicative.Permutations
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
