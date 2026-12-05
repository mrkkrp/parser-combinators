module Bench.Monad.NonEmpty (benchmarks) where

import Lynceus

import Bench.Utils
import Control.Monad.Combinators.NonEmpty
import SampleParser

benchmarks :: Group
benchmarks =
  group
    "monad-nonempty"
    [ accepting "endBy1" (endBy1 a comma) asCommasEnded,
      accepting "sepBy1" (sepBy1 a comma) asCommas,
      accepting "sepEndBy1" (sepEndBy1 a comma) asCommasEnded,
      accepting "some" (some a) as,
      accepting "someTill" (someTill a dot) asDot
    ]
  where
    a = char 'a'
    comma = char ','
    dot = char '.'
