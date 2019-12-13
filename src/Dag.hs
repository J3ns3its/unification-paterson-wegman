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



makeDag :: Expr -> Int -> Dag -> VarMap 
  -> MakeCtx -- (nextNum, thisKnotNumber, Dag)
makeDag (Var name) nexNum dag varMap =
  -- todo lookup VarMap
  (nexNum +1, [nexNum],
   IntMap.insert nexNum (DagKnot (KVar name) [] [] []) dag, varMap)
makeDag (Fun name []) nexNum dag varMap =
  (nexNum +1, [nexNum],
   IntMap.insert nexNum (DagKnot (KFun name) [] [] []) dag, varMap)
makeDag (Fun name exprS) nexNum dagIn varMapIn =
  (thisNum +1, [thisNum],
   IntMap.insert thisNum (DagKnot (KFun name) [] sonS []) dag', varMap')
  where
    (thisNum, sonS, dag', varMap') = foldl' foldAux (nexNum, [], dagIn, varMapIn) exprS
    -- update parentsInfo in sons
    
makeDag _ _ _ _ = undefined


foldAux :: MakeCtx -> Expr -> MakeCtx
foldAux ctx@(nexNum, _, dag, varMap) expr =
  aux ctx (makeDag expr nexNum dag varMap )
  where
    -- Context is updated, sons is the only value kept with new son added
    aux :: MakeCtx -> MakeCtx -> MakeCtx
    aux (_, sonS, _, _) (nexNum, [thisNum], dag, varMap) =
      (nexNum, (thisNum : sonS), dag, varMap)

