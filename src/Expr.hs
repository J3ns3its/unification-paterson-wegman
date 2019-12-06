module Expr(
  Expr(..)
  ) where

data Expr = Var String | Fun String [Expr]
  deriving (Eq
           )

instance Show Expr where
  show (Var str) =
    str
  show (Fun str exprS) = str ++ "(" ++ aux exprS ++ ")"
    where
      aux :: [Expr] -> String
      aux (expr:exprS1@(_:_)) = show expr ++ ", " ++ aux exprS1
      aux [expr] = show expr
      aux [] = ""
