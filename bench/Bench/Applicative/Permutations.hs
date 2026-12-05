-- | The permutation parsers of "Control.Applicative.Permutations", measured
-- on components that parse one token each.
module Bench.Applicative.Permutations (benchmarks) where

import qualified Control.Applicative as A
import Data.List (intersperse, permutations)
import Lynceus

import Bench.Parser
import Bench.Utils
import Control.Applicative.Permutations
import Control.Monad.Combinators (many)

benchmarks :: Group
benchmarks =
  group
    "applicative-permutations"
    [ accepting
        "runPermutation"
        (many (runPermutation required <* char ';'))
        (orders id),
      accepting
        "runPermutation defaults"
        (many (runPermutation defaulted <* char ';'))
        (orders (filter (`notElem` "bdf"))),
      accepting
        "intercalateEffect"
        (many (intercalateEffect (char ',') required <* char ';'))
        (orders (intersperse ',')),
      accepting
        "intercalateEffect defaults"
        (many (intercalateEffect (char ',') defaulted <* char ';'))
        (orders (intersperse ',' . filter (`notElem` "bdf"))),
      bench "ap" (nf (fmap (built ap)) alphabets),
      bench "liftA2" (nf (fmap (built (A.liftA2 (:)))) alphabets)
    ]
  where
    required = traverse (toPermutation . char) components
    defaulted = traverse (toPermutationWithDefault '_' . char) components
    ap x xs = (:) <$> x <*> xs

-- | The characters that the components parse.
components :: String
components = "abcdefgh"

-- | Inputs that list the components in different orders, each altered by
-- the function and ended by a semicolon.
orders :: (String -> String) -> String
orders f =
  concatMap ((++ ";") . f) (take (n `quot` 10) (permutations components))

-- | Orders of the letters of the alphabet.
alphabets :: [String]
alphabets = take 100 (permutations ['a' .. 'z'])

-- | Build a permutation of the letters in the given order with the
-- function that adds a component, and parse the letters in alphabetical
-- order with it.
built ::
  ( Permutation Parser Char ->
    Permutation Parser String ->
    Permutation Parser String
  ) ->
  String ->
  String
built add order =
  case runParser (runPermutation permutation) ['a' .. 'z'] of
    Left _ -> error "the permutation does not parse the alphabet"
    Right x -> x
  where
    permutation = foldr (add . toPermutation . char) (pure []) order
