module Control.Monad.Combinators.ExprSpec (spec) where

import Control.Monad
import Data.List (delete)
import Test.Hspec
import Test.QuickCheck

import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import SampleParser
import Test.Utils

spec :: Spec
spec =
  describe "makeExprParser" $ do
    context "when given valid rendered AST" $
      it "can parse it back" . property $ \node ->
        parse expr (showNode node) `shouldBe` Right node
    context "when stream is empty"
      $ it "signals correct parse error"
      $ parse expr "" `shouldBe` Left (err 0 termStart)
    context "when term is missing" $
      it "signals correct parse error" $ do
        parse expr "-" `shouldBe` Left (err 1 (drop 1 termStart))
        parse expr "(" `shouldBe` Left (err 1 termStart)
        parse expr "*" `shouldBe` Left (err 0 termStart)
        parse expr "1+" `shouldBe` Left (err 2 termStart)
    context "when operator is missing" $
      it "signals correct parse error" . property $ \a b -> do
        let a' = inParens a
        parse expr (a' ++ inParens b)
          `shouldBe` Left (err (length a') (EndOfInput : operators))
    context "when the second part of a ternary operator is missing"
      $ it "signals correct parse error"
      $ parse expr "1?2"
        `shouldBe` Left (err 3 (Label "digit" : Tokens ":" : operators))
    context "when non-associative operators are chained"
      $ it "signals correct parse error"
      $ parse expr "1%2%3"
        `shouldBe` Left
          ( err
              3
              (Label "digit" : EndOfInput : delete (Tokens "%") operators)
          )
    context "when unary operators are combined" $ do
      it "applies the prefix operator first" $
        parse expr "-1!" `shouldBe` Right (Fac (Neg (Val 1)))
      it "does not allow repeating prefix operators" $
        parse expr "--1" `shouldBe` Left (err 1 (drop 1 termStart))
      it "does not allow repeating postfix operators" $
        parse expr "1!!"
          `shouldBe` Left
            (err 2 (EndOfInput : delete (Tokens "!") operators))
    context "when the table is empty" $
      it "parses terms only" $ do
        let p = makeExprParser term []
        parse p "(1)" `shouldBe` Right (Val 1)
        parse p "1+2" `shouldBe` Left (err 1 [Label "digit", EndOfInput])
    context "when operators at one level differ in associativity" $
      it "does not chain them" $ do
        let p =
              makeExprParser
                term
                [[InfixL (Sub <$ char '-'), InfixR (Exp <$ char '^')]]
        parse p "1^2^3" `shouldBe` Right (Exp (Val 1) (Exp (Val 2) (Val 3)))
        parse p "1-2^3"
          `shouldBe` Left (err 3 [Label "digit", Tokens "-", EndOfInput])

data Node
  = -- | literal value
    Val Integer
  | -- | negation (prefix unary)
    Neg Node
  | -- | factorial (postfix unary)
    Fac Node
  | -- | modulo
    Mod Node Node
  | -- | summation (addition)
    Sum Node Node
  | -- | subtraction
    Sub Node Node
  | -- | product
    Pro Node Node
  | -- | division
    Div Node Node
  | -- | exponentiation
    Exp Node Node
  | -- | ternary conditional operator
    If Node Node Node
  deriving (Eq, Show)

-- | Precedence level of the node, the lower the tighter it binds.
level :: Node -> Int
level (Val _) = 0
level (Neg _) = 0
level (Fac _) = 0
level (Mod _ _) = 0
level (Exp _ _) = 1
level (Pro _ _) = 2
level (Div _ _) = 2
level (Sum _ _) = 3
level (Sub _ _) = 3
level (If _ _ _) = 4

showNode :: Node -> String
showNode (Val x) = show x
showNode n@(Neg x) = "-" ++ showGT n x
showNode n@(Fac x) = showGT n x ++ "!"
showNode n@(Mod x y) = showGE n x ++ "%" ++ showGE n y
showNode n@(Sum x y) = showGT n x ++ "+" ++ showGE n y
showNode n@(Sub x y) = showGT n x ++ "-" ++ showGE n y
showNode n@(Pro x y) = showGT n x ++ "*" ++ showGE n y
showNode n@(Div x y) = showGT n x ++ "/" ++ showGE n y
showNode n@(Exp x y) = showGE n x ++ "^" ++ showGT n y
showNode n@(If c x y) = showGE n c ++ "?" ++ showGT n x ++ ":" ++ showGT n y

showGT :: Node -> Node -> String
showGT parent node =
  (if level node > level parent then showCmp else showNode) node

showGE :: Node -> Node -> String
showGE parent node =
  (if level node >= level parent then showCmp else showNode) node

showCmp :: Node -> String
showCmp node = (if level node == 0 then showNode else inParens) node

inParens :: Node -> String
inParens x = "(" ++ showNode x ++ ")"

instance Arbitrary Node where
  arbitrary = sized arbitraryN0

arbitraryN0 :: Int -> Gen Node
arbitraryN0 n =
  frequency
    [ (1, Mod <$> leaf <*> leaf),
      (9, arbitraryN1 n)
    ]
  where
    leaf = arbitraryN1 (n `div` 2)

arbitraryN1 :: Int -> Gen Node
arbitraryN1 n =
  frequency
    [ (1, Neg <$> arbitraryN2 n),
      (1, Fac <$> arbitraryN2 n),
      (7, arbitraryN2 n)
    ]

arbitraryN2 :: Int -> Gen Node
arbitraryN2 0 = Val . getNonNegative <$> arbitrary
arbitraryN2 n =
  (join . elements)
    [ pure Sum,
      pure Sub,
      pure Pro,
      pure Div,
      pure Exp,
      If <$> leaf
    ]
    <*> leaf
    <*> leaf
  where
    leaf = arbitraryN0 (n `div` 2)

-- Here we use a table of operators that makes use of all features of
-- 'makeExprParser'. Then we generate abstract syntax tree (AST) of complex
-- but valid expressions and render them to get their textual
-- representation.

expr :: Parser Node
expr = makeExprParser term table

term :: Parser Node
term = between (char '(') (char ')') expr <|> (Val . read <$> some digit)

table :: [[Operator Parser Node]]
table =
  [ [ Prefix (Neg <$ char '-'),
      Postfix (Fac <$ char '!'),
      InfixN (Mod <$ char '%')
    ],
    [InfixR (Exp <$ char '^')],
    [ InfixL (Pro <$ char '*'),
      InfixL (Div <$ char '/')
    ],
    [ InfixL (Sum <$ char '+'),
      InfixL (Sub <$ char '-')
    ],
    [TernR ((If <$ char ':') <$ char '?')]
  ]

-- | Items that are expected where a term may start.
termStart :: [Item]
termStart = [Tokens "-", Tokens "(", Label "digit"]

-- | Items that are expected after a complete term.
operators :: [Item]
operators = Tokens . pure <$> "!%^*/+-?"
