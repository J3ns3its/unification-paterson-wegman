module PostProc(
  postProc,
  checkResult
)where

import Dag
import Expr
import Finish

import qualified Data.IntMap.Strict as IntMap
import qualified Data.HashMap.Strict as HMap
import Data.Tuple.Extra(both, second)
import Data.List(foldl')

-- subsitutes variables
postProc :: Dag -> [(Int, Int)] -> [(Expr, Expr)]
postProc dag eqClsS = foldl' fun exprS [0.. (length exprS -1)] 
  where
    exprS = eqClsToExpr eqClsS dag
  

eqClsToExpr :: [(Int, Int)] -> Dag -> [(Expr, Expr)]
eqClsToExpr eqClsS dag = map (both getExpr) valList
  where
    valList = filter (not . Dag.dkIsFun . (IntMap.!) dag . fst) eqClsS
    getExpr :: Int -> Expr
    getExpr knot = 
      case  dkGetVal curKnot of
        (KVar str) -> (Var str)
        (KFun str) -> (Fun str (map getExpr . reverse . dkGetSon $ curKnot))
      where
        curKnot = (IntMap.!) dag knot
        


-- applies subsitution to expr
replaceExpr :: (Expr, Expr) -> Expr -> Expr
replaceExpr tplIn (Fun str para) = Fun str $ map (replaceExpr tplIn) para
replaceExpr ((Var str1), repExpr) (Var str2) | str1 == str2 = repExpr
                                             | otherwise    = (Var str2)

-- takes subsitution at index at applies it to the entire list
fun :: [(Expr, Expr)] -> Int -> [(Expr, Expr)]
fun exprS idx = map (second $ replaceExpr curExp) exprS
  where 
    curExp = -- head $ drop (idx) exprS
             (!!) exprS  idx

--imap :: (Int -> a -> b) -> [a] -> [b]
--imap fun list = uncurry (map fun) $ zip [0 ..] list

checkResult :: (Expr, Expr) -> [(Expr, Expr)] -> Bool
checkResult (expr1,expr2) subS =
  foldl' (flip replaceExpr) expr1 subS == foldl' (flip replaceExpr) expr2 subS

--data Com = HMap.HashMap String Bool

--S :: [(Int, Int)] -> Dag -> Com -> 

