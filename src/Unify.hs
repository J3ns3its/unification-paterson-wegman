module Unify where

Data SExpr = SVar String | SFun String [SExpr]
Data IExpr = IVar Int | IFun Int [IExpr]

type SordSub = [(Str, SExpr)]
type SnonSub = [(Str, SExpr)]

type IordSub = [(Int, IExpr)]
type InonSub = [(Int, IExpr)]

--apply :: Subs -> Expr -> Expr
