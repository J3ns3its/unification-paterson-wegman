module Dag(
  Dag,
  makeDag -- testing only
  ) where
import Expr
import Data.List(foldl')
import qualified Data.HashMap.Strict as HMap
import qualified Data.IntMap.Strict as IntMap
--import qualified Control.Monad.Trans.State.Strict as State

data KnotValue = KVar String | KFun String 
  deriving (Eq, Show)

data DagKnot = DagKnot KnotValue -- value of knot
               [Int]   -- parents
               [Int]   -- sons
               [Int]   -- undirected edges
  deriving (Eq, Show)

--type intMap Map.Map
type Dag = IntMap.IntMap DagKnot

type VarMap = HMap.HashMap String Int

-- (nextNum, [sons], dag, varMap)
type MakeCtx = (Int, [Int], Dag, VarMap)

--initMakeDag :: Expr -> Expr -> Dag
--initMakeDag 

-- ReturnValue:
-- (nextNum, thisKnotNumber (must be a List with one element), Dag, VarMap)
makeDag :: Expr -> Int -> Dag -> VarMap 
  -> MakeCtx 

makeDag (Var name) nexNum dag varMap = 
  case getKnot of
    Nothing -> (nexNum +1, [nexNum],
       IntMap.insert nexNum (DagKnot (KVar name) [] [] []) dag,
       HMap.insert name nexNum varMap)
    Just knotNumber -> (nexNum, [knotNumber], dag, varMap)
  where
    getKnot = HMap.lookup name varMap
makeDag (Fun name []) nexNum dag varMap =
  (nexNum +1, [nexNum],
   IntMap.insert nexNum (DagKnot (KFun name) [] [] []) dag, varMap)
makeDag (Fun name exprS) nexNum dag0 varMapIn =
  (thisNum +1, [thisNum],
   IntMap.insert thisNum (DagKnot (KFun name) [] sonS []) dag2, varMap')
  where
    (thisNum, sonS, dag1, varMap') =
      foldl' foldAux (nexNum, [], dag0, varMapIn) exprS
    -- update parentsInfo in sons
    dag2 = foldl' (\dag son -> IntMap.alter (insertParent thisNum) son dag) dag1 sonS



foldAux :: MakeCtx -> Expr -> MakeCtx
foldAux ctx@(nexNumIn, _, dagIn, varMapIn) expr =
  aux ctx (makeDag expr nexNumIn dagIn varMapIn )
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
insertParent newPar (Just (DagKnot value par sons uni)) =
  Just (DagKnot value (newPar: par) sons uni)
insertParent newPar Nothing =
  error $ "assert_failed: son not found from Parent: " ++ show newPar
