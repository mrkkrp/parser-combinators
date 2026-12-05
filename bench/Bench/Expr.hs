{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

-- | 'makeExprParser' from "Control.Monad.Combinators.Expr", measured on
-- each kind of operator and on a grammar that uses all of them.
module Bench.Expr (benchmarks) where

import Control.DeepSeq
import Data.Char (digitToInt)
import Data.List (intercalate)
import GHC.Generics (Generic)
import Lynceus

import Bench.Parser
import Bench.Utils
import Control.Monad.Combinators
import Control.Monad.Combinators.Expr

data Expr
  = Val Int
  | Neg Expr
  | Fac Expr
  | Mod Expr Expr
  | Sum Expr Expr
  | Sub Expr Expr
  | Pro Expr Expr
  | Div Expr Expr
  | Exp Expr Expr
  | If Expr Expr Expr
  deriving (Generic, NFData)

benchmarks :: Group
benchmarks =
  group
    "expr"
    [ accepting "InfixL" (expr [[InfixL (Sum <$ char '+')]]) (chain '+'),
      accepting "InfixR" (expr [[InfixR (Exp <$ char '^')]]) (chain '^'),
      accepting
        "InfixN"
        (many (expr [[InfixN (Mod <$ char '%')]] <* char ';'))
        (statements "1%2"),
      accepting
        "Prefix"
        (many (expr [[Prefix (Neg <$ char '-')]] <* char ';'))
        (statements "-1"),
      accepting
        "Postfix"
        (many (expr [[Postfix (Fac <$ char '!')]] <* char ';'))
        (statements "1!"),
      accepting
        "TernR"
        (expr [[TernR ((If <$ char ':') <$ char '?')]])
        (concat (replicate (n `quot` 8) "1?2?3:4:") ++ "5"),
      accepting
        "levels"
        (many (expr (replicate 10 [InfixL (Sum <$ char '+')]) <* char ';'))
        (concat (replicate (n `quot` 10) "1;")),
      accepting "arithmetic" (expr arithmetic) program
    ]

-- | Build an expression parser from the operator table.
expr :: [[Operator Parser Expr]] -> Parser Expr
expr table = go
  where
    go = makeExprParser term table
    term = between (char '(') (char ')') go <|> Val . digitToInt <$> digit

-- | A table of all kinds of operators on five levels of precedence.
arithmetic :: [[Operator Parser Expr]]
arithmetic =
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

-- | Digits joined by the operator.
chain :: Char -> String
chain op = intercalate [op] (replicate (n `quot` 2) "1")

-- | The expression ended by a semicolon, repeated.
statements :: String -> String
statements e = concat (replicate (n `quot` (length e + 1)) (e ++ ";"))

-- | An expression that uses every operator of 'arithmetic'.
program :: String
program =
  intercalate "+" (replicate (n `quot` 16) "(1*2-3/4)^-5!%6") ++ "?7:8"
