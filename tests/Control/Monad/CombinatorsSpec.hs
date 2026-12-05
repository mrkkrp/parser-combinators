{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

module Control.Monad.CombinatorsSpec (spec) where

import Test.Hspec

import Control.Monad.Combinators
import qualified Test.Combinators as T

spec :: Spec
spec =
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
