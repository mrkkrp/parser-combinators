module Control.Applicative.Combinators.NonEmptySpec (spec) where

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Test.Hspec
import Test.QuickCheck

import qualified Control.Applicative.Combinators as C
import Control.Applicative.Combinators.NonEmpty
import SampleParser
import Test.Utils

spec :: Spec
spec = do
  describe "some"
    $ it "agrees with the list version"
    $ some a `agrees` C.some a
  describe "endBy1"
    $ it "agrees with the list version"
    $ endBy1 a sep `agrees` C.endBy1 a sep
  describe "someTill"
    $ it "agrees with the list version"
    $ someTill letter end `agrees` C.someTill letter end
  describe "sepBy1"
    $ it "agrees with the list version"
    $ sepBy1 a sep `agrees` C.sepBy1 a sep
  describe "sepEndBy1"
    $ it "agrees with the list version"
    $ sepEndBy1 a sep `agrees` C.sepEndBy1 a sep
  where
    a = char 'a'
    sep = char '-'
    end = char 'x'

-- | Check that the parsers behave identically, up to the list type.
agrees :: Parser (NonEmpty Char) -> Parser String -> Property
agrees p = agree (strings "a-x" 6) (NE.toList <$> p)
