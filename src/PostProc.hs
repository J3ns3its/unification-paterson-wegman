module PostProc(
  --postProc,
  --checkResult,
  makeRefMapInit,
  RefMap
)where

import Dag
import Expr
import Finish
import Debug.Trace

import qualified Data.IntMap.Strict as IntMap
import qualified Data.HashMap.Strict as HMap
import Data.Tuple.Extra(both, first, second)
import Data.List(foldl')

type RefMap = IntMap.IntMap Expr

makeRefMapInit :: Dag -> [(Int, Int)] -> RefMap
makeRefMapInit dag ordSubS = makeRefMap dag (map fst ordSubS) $ IntMap.fromList ordSubS
    

makeRefMap :: Dag -> [Int] -> IntMap.IntMap Int -> RefMap
makeRefMap dag varS ordSubs = undefined
{-
  foldl' addRef IntMap.empty varS
  where
    -- adds knot to RefMap, recursive Calls for Knots in Substitution
    addRef :: RefMap -> Int -> RefMap
    addRef refMap0 knotNum =
      if IntMap.member knotNum refMap0 -- check if alredy in RefMap
      then refMap0 -- no op     
      else case dkGetVal dagKnot of
        (KVar name) ->
          if ordSubNum == knotNum -- Var is substituted by itself
          then IntMap.insert knotNum (Var name) refMap0
          else case dkGetVal . (IntMap.!) dag $ ordSubNum of
            (KVar _) ->
              -- computes Value of ordSubNum before adding reference to that value
              IntMap.insert knotNum ((IntMap.!) refMap1 ordSubNum) refMap1
            -- Adds reference from Var to Func, then calls addref for Func.
            (KFun _) ->
              addRef (IntMap.insert knotNum (FuncRef ordSubNum) refMap0) ordSubNum
            where
              refMap1 = addRef refMap0 ordSubNum              
        (KFun name) ->   
            -- calls addReff for sons of Fun before adding reference for Fun
            IntMap.insert knotNum (Fun name refSons) refMap1
            where
              knotSons = dkGetSon dagKnot
              -- Expr List of Parameter of the current Function Knot
              refSons = map ((IntMap.!) refMap1) knotSons
              refMap1 = foldl' addRef refMap0 knotSons
      where
        ordSubNum = (IntMap.!) ordSubs knotNum
        dagKnot = (IntMap.!) dag knotNum 
        




toExpr :: Dag -> Int -> Expr
toExpr dag knot = 
  case  dkGetVal curKnot of
    (KVar str) -> (Var str)
    (KFun str) -> (Fun str (map (toExpr dag) . reverse . dkGetSon $ curKnot))
  where
    curKnot = (IntMap.!) dag knot
        


-- subsitutes variables
postProc :: Dag -> [(Int, Int)] -> [(Expr, Expr)]
postProc dag eqClsS = foldl' fun exprS [0.. (length exprS -1)] 
  where
    exprS = eqClsToExpr eqClsS dag
  

eqClsToExpr :: [(Int, Int)] -> Dag -> [(Expr, Expr)]
eqClsToExpr eqClsS dag = map (both (toExpr dag)) valList
  where
    -- drops all Fun f -> Fun f subs
    valList = filter (not . Dag.dkIsFun . (IntMap.!) dag . fst) eqClsS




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

-- pps :: [(Int, Int)] -> Dag -> Com -> [(Expr, Expr)]

-}
