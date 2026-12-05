module Test.Utils
  ( err,
    strings,
    forEach,
    agree,
  )
where

import Control.Monad
import qualified Data.Set as E
import Test.QuickCheck

import SampleParser

-- | Construct a 'ParseError'.
err :: Int -> [Item] -> ParseError
err o = ParseError o . E.fromList

-- | All strings over the alphabet up to the given length.
strings :: [Char] -> Int -> [String]
strings alphabet n = [0 .. n] >>= (`replicateM` alphabet)

-- | Check the property for every value, reporting the first failing one.
forEach :: (Show a, Testable prop) => [a] -> (a -> prop) -> Property
forEach xs f = once . conjoin $ [counterexample (show x) (f x) | x <- xs]

-- | Check that the parsers behave identically on the inputs.
agree :: (Eq a, Show a) => [String] -> Parser a -> Parser a -> Property
agree inputs p q = forEach inputs $ \s -> runParser p s === runParser q s
