-- | The combinators of "Control.Applicative.Combinators.NonEmpty", measured
-- on one-token parsers.
module Bench.Applicative.NonEmpty (benchmarks) where

import Lynceus

import Bench.Parser
import Bench.Utils
import Control.Applicative.Combinators.NonEmpty

benchmarks :: Group
benchmarks =
  group
    "applicative-nonempty"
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
