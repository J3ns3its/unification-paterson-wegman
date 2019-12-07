module Dag(
  Dag(..)
  ) where
import Expr



data Dag = Dag Expr -- value of knot
           [Dag]   -- parents
           [Dag]   -- sons
           [Dag]   -- undirected edges

{-
initMakeDag :: Expr -> Dag
initMakeDag

makeDag :: Expr -> Expr -> Dag
makeDag par var@(Var _)    = Dag var [par] [] []
makeDag par fun@(Fun _ []) = Dag var [par] [] []
makeDag par fun@(Fun _ exprS) = Dag var [par] [] []
-}
