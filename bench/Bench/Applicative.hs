-- | The combinators of "Control.Applicative.Combinators", measured on
-- one-token parsers.
module Bench.Applicative (benchmarks) where

import Lynceus

import Bench.Parser
import Bench.Utils
import Control.Applicative.Combinators

benchmarks :: Group
benchmarks =
  group
    "applicative"
    [ accepting
        "between"
        (many (between (char '(') (char ')') a))
        parenthesized,
      accepting "choice" (many (choice (char <$> "jihgfedcba"))) letters,
      accepting "count" (count n a) as,
      accepting "count' empty" (many (count' 1 0 a <* dot)) dots,
      accepting "count' optional" (count' 0 n a) as,
      accepting "count' required" (count' n n a) as,
      accepting "count' stopped" (count' 0 (2 * n) a) as,
      accepting "eitherP" (many (eitherP (char 'b') a)) abab,
      accepting "endBy" (endBy a comma) asCommasEnded,
      accepting "endBy1" (endBy1 a comma) asCommasEnded,
      accepting "manyTill" (manyTill a dot) asDot,
      accepting "manyTill_" (manyTill_ a dot) asDot,
      accepting "option" (many (option 'c' a <* char 'b')) asBees,
      accepting "sepBy" (sepBy a comma) asCommas,
      accepting "sepBy empty" (many (sepBy a comma <* dot)) dots,
      accepting "sepBy1" (sepBy1 a comma) asCommas,
      accepting "sepEndBy" (sepEndBy a comma) asCommas,
      accepting "sepEndBy ended" (sepEndBy a comma) asCommasEnded,
      accepting "sepEndBy1" (sepEndBy1 a comma) asCommas,
      accepting "sepEndBy1 ended" (sepEndBy1 a comma) asCommasEnded,
      accepting "sepEndBy1 single" (many (sepEndBy1 a comma <* dot)) asDots,
      accepting "skipCount" (skipCount n a) as,
      accepting "skipMany" (skipMany a) as,
      accepting "skipManyTill" (skipManyTill a dot) asDot,
      accepting "skipSome" (skipSome a) as,
      accepting "skipSomeTill" (skipSomeTill a dot) asDot,
      accepting "someTill" (someTill a dot) asDot,
      accepting "someTill_" (someTill_ a dot) asDot
    ]
  where
    a = char 'a'
    comma = char ','
    dot = char '.'
