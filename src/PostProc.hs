{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
module PostProc(
  --postProc,
  --checkResult,
  makeRefMap,
  RefMap
)where

import Dag
import Expr
import Finish
import Unify
import IUnify

import Debug.Trace
import qualified Data.IntMap.Strict as IntMap
import qualified Data.HashMap.Strict as HMap
import Data.Tuple.Extra(both, first, second)
import Data.List(foldl')

import Control.Monad
import Control.Monad.ST                      as ST
import qualified Data.Vector                 as VB
import qualified Data.Vector.Mutable         as VBM
import qualified Data.Vector.Unboxed         as V
import qualified Data.Vector.Unboxed.Mutable as VM

type RefMap = VB.Vector (XExpr Int Int)



-- ****************************************************************************

makeRefMap :: Int -> Int -> Dag -> VarMap -> RefMap
makeRefMap nVar nTerm dag@(Dag (termMap, parMap)) varMap = ST.runST $ do
  refMap <- VBM.replicate (nVar + nTerm) (XRef (-1))
  VB.imapM_ (addRef refMap) varMap
  refMapF <- VB.unsafeFreeze refMap
  return refMapF
  where
    idxTermMap :: Int -> XTerm
    idxTermMap idx = (VB.!) termMap $ idx - nVar
    -- adds knot to RefMap, recursive Calls for Knots in Substitution
    addRef :: forall s . VBM.MVector s (XExpr Int Int) -> Int -> (Maybe Int) -> ST s ()
    addRef _ idx Nothing = error $ "no eq Class for idx: " ++ show idx
    addRef refMapIn idx (Just eqCls) = do
      -- check if alredy in RefMap
      isInit <- VBM.read refMapIn idx 
      if isInit /= (XRef (-1))
        then return ()
        else
        case eqCls < nVar of -- Var is substituted by itself
          True ->
            if eqCls == idx
            then do VBM.write refMapIn idx (XVar idx)
                    return ()
            -- computes Value of ordSubNum before adding reference to that value
            else do addRefAux refMapIn eqCls 
                    VBM.write refMapIn idx =<< VBM.read refMapIn eqCls
                    return ()
          -- Adds reference from Var to Func, then calls addref for Func.                  
          False -> do VBM.write refMapIn idx (XRef eqCls)
                      addRefAux refMapIn eqCls
                      return ()
    addRefAux :: forall s . VBM.MVector s (XExpr Int Int) -> Int -> ST s()
    addRefAux refMapIn idx = do
      case idx < nVar of
        True -> do addRef refMapIn idx $ (VB.!) varMap idx
                   return ()
        False -> do
          let (XTerm name sonS) = idxTermMap idx
          -- calls addReff for sons of Fun before adding reference for Fun
          mapM_ (addRefAux refMapIn) sonS
          sonRefS <- mapM (VBM.read refMapIn) sonS
          VBM.write refMapIn idx (XFunc name sonRefS) 
          return ()

        



{-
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
