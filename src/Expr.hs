{-# LANGUAGE DeriveGeneric #-} -- required for instance NFData RExpr
module Expr(
  Expr(..)
  ) where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq

data Expr = Var String | Fun String [Expr] | FuncRef Int
  deriving (Eq, Generic)
instance NFData Expr


instance Show Expr where
  show (FuncRef num) = show num
  show (Var str) =
    str
  show (Fun str exprS) = str ++ "(" ++ aux exprS ++ ")"
    where
      aux :: [Expr] -> String
      aux (expr:exprS1@(_:_)) = show expr ++ ", " ++ aux exprS1
      aux [expr] = show expr
      aux [] = ""
