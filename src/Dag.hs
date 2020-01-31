{-# LANGUAGE DeriveGeneric #-} -- required for instance NFData RExpr
module Dag(
  Dag,
  DagKnot,
  KnotValue(..),
  makeDag,
  makeDot,
  dkGetVal,
  dkIsFun,
  dkGetSon,
  dkGetPar,
  kvName
  ) where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq

import Expr
import Data.List(foldl')
import qualified Data.HashMap.Strict as HMap
import qualified Data.IntMap.Strict as IntMap
--import qualified Control.Monad.Trans.State.Strict as State

data KnotValue = KVar String | KFun String
  deriving (Eq, Show, Generic)
instance NFData KnotValue

data DagKnot = DagKnot {dkGetVal :: KnotValue, -- value of knot
               dkGetPar :: [Int],   -- parents
               dkGetSon :: [Int] }  -- sons
  deriving (Eq, Show, Generic)
instance NFData DagKnot

kvName :: KnotValue -> String
kvName (KVar name) = name
kvName (KFun name) = name

dkIsFun :: DagKnot -> Bool
dkIsFun (DagKnot (KFun _) _ _) = True
dkIsFun _                      = False


type Dag = IntMap.IntMap DagKnot

type VarMap = HMap.HashMap String Int

-- (nextNum, [sons], dag, varMap)
type MakeCtx = (Int, [Int], Dag, VarMap)

-- Returns reduced dag and number of root knot.
-- No undirected edges are added.
makeDag :: (Expr, Expr) -> (Int, Dag)
-- parentpointer to the rootknot is deleted in the finished dag
makeDag (expr1, expr2) = (rootNum, delParent son1 . delParent son2 $ dag)
  where
    [son1, son2] = dkGetSon . (IntMap.!) dag $ rootNum
    (_, [rootNum], dag, _) =
      -- rootknot is added, allows easier traversation of the two expr
      makeDagAux (Fun "/" [expr1, expr2]) 0 IntMap.empty HMap.empty
    delParent :: Int -> Dag -> Dag
    delParent knot dagIn =
      IntMap.adjust (\(DagKnot kVal kPar kSon) -> (DagKnot kVal (tail kPar) kSon)) knot dagIn
      
-- ReturnValue:
-- (nextNum, thisKnotNumber (must be a List with one element), Dag, VarMap)
makeDagAux :: Expr -> Int -> Dag -> VarMap -> MakeCtx 
makeDagAux (Var name) nexNum dag varMap =
  --  checks if var is already in dag
  case getKnot of
    Nothing -> (nexNum +1, [nexNum],
       IntMap.insert nexNum (DagKnot (KVar name) [] []) dag,
       HMap.insert name nexNum varMap)
    -- old knot is shared, no new knot is created               
    Just knotNumber -> (nexNum, [knotNumber], dag, varMap)
  where
    getKnot = HMap.lookup name varMap
makeDagAux (Fun name []) nexNum dag varMap =
  (nexNum +1, [nexNum],
   IntMap.insert nexNum (DagKnot (KFun name) [] []) dag, varMap)
makeDagAux (Fun name exprS) nexNum dag0 varMapIn =
  (thisNum +1, [thisNum],
   IntMap.insert thisNum (DagKnot (KFun name) [] sonS) dag2, varMap')
  where
    -- call makeDagAux on Parameters via foldAux
    (thisNum, sonS, dag1, varMap') =
      foldl' foldAux (nexNum, [], dag0, varMapIn) exprS
    -- update parentsInfo in sons
    dag2 = foldl' (\dag son -> IntMap.alter (insertParent thisNum) son dag) dag1 sonS



-- calls makeDagAux for expr, sonList is updated with its knotidx 
foldAux :: MakeCtx -> Expr -> MakeCtx
foldAux ctx@(nexNumIn, _, dagIn, varMapIn) expr =
  aux ctx (makeDagAux expr nexNumIn dagIn varMapIn )
  where
    -- Context is updated, sons is the only value kept with new son added
    -- sonlist of the second Parameter must contain exactly one Element
    aux :: MakeCtx -> MakeCtx -> MakeCtx
    aux (_, sonS, _, _) (nexNum, [thisNum], dag, varMap) =
      (nexNum, (thisNum : sonS), dag, varMap)
    aux _ (_, thisNum, _, _) =
      error $ "assert_failed: List should have contained one element"
      ++ show thisNum

insertParent :: Int -> Maybe DagKnot -> Maybe DagKnot
insertParent newPar (Just (DagKnot value par sons)) =
  Just (DagKnot value (newPar: par) sons)
insertParent newPar Nothing =
  error $ "assert_failed: son not found from Parent: " ++ show newPar

-- genereates dot file contents to display dag
makeDot :: Dag -> Int -> String
makeDot dag maxKnotNum =
  strHead ++ (concat.map (makeDotKnot dag) $ [0..maxKnotNum]) ++ "}"
  where
    strHead = "digraph G {\n// if the value of the attribute \"ordering\" is\
  \ \"in\", then the inedges of a\n// node must appear left-to-right in the\
    \same order in which they are defined\n// in the input.\n node [ordering=\
    \ \"out\"]\n node [shape=none, height=0.25, fixedsize=\"true\"]\n"

makeDotKnot :: Dag -> Int -> String
makeDotKnot dag knotNumber =
  num ++ " [label=\"" ++ num ++ ":" ++ kvName knotName  ++ "\"]\n"  ++
  (concat $ zipWith aux [0..] sonS) ++ "\n"
  where
    (DagKnot knotName _ sonS) = (IntMap.!) dag knotNumber
    num = show knotNumber
    aux :: Int -> Int -> String
    aux idx sonNum = num ++ " -> " ++ show sonNum ++
      "[label=\"" ++ show idx ++ "\"]\n"


