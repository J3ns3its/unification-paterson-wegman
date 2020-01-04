module Finish (
  finishMain,
  eqCls,
  ifAux1
  )where

import Dag
import Data.Tuple.Extra(both, second)

import Data.List(foldl')
import qualified Data.IntMap.Strict as IntMap


-- map from knotnumber to Equivalence Class
--type PtrMap = IntMap.IntMap Int


-- ****************************************************************************
-- Types
-- ****************************************************************************
type DagInfo = IntMap.IntMap InfoData

data InfoData = InfoData {isFinished :: Bool,
                          eqCls :: Maybe Int,
                          linkedKnots :: [Int]} -- unidirected edge
  deriving (Eq, Show)


dagInfoDefault :: Int -> DagInfo
dagInfoDefault rootIdx =
  IntMap.fromList . zip [0.. rootIdx -1] . repeat $ (InfoData False Nothing [])

-- Marks knot 'knot' as finished.
-- Note: setFinished is always called after setEqCls was called. Thus there
-- is no need here to check for non-existing knot entries in the dagInfo.
setFinished :: Int -> DagInfo -> DagInfo
setFinished knot dagInfo = IntMap.adjust aux knot dagInfo
  where
    aux :: InfoData -> InfoData
    aux (InfoData _ cls edg) = (InfoData True cls edg)

-- error if eqClass exists that is not knot itself,
-- Boolean in retValue marks if data has been updated
setEqCls :: DagInfo -> Int -> Int -> (Bool, DagInfo)
setEqCls dagInfo knot eqClsIn = 
  case (IntMap.!) dagInfo knot of
   (InfoData _ (Just cls)  _) ->
     if cls == eqClsIn
     then (False, dagInfo)
     else error " todo exception"
   (InfoData fin Nothing edg) ->
     (True, IntMap.insert knot (InfoData fin (Just eqClsIn) edg) dagInfo)

-- creates undirected edges in both knots between each other
-- setLink requires an completly initialized DagInfo to work
setLink :: DagInfo -> (Int, Int) -> DagInfo
setLink dagInfo0 (knot1, knot2) = aux knot2 knot1 . aux knot1 knot2 $ dagInfo0
  where
    aux :: Int -> Int -> DagInfo -> DagInfo
    aux knt1 knt2 dagInfo1 =
      (IntMap.adjust) (\(InfoData fin eq link) ->
                         InfoData fin eq (knt2:link)) knt1 dagInfo1 


-- ****************************************************************************
-- Boiler plate  
-- ****************************************************************************
finishMain :: (Int, Dag) -> [(Int, Int)] 
finishMain (rootIdx, dag) =
  map (second (unMaybe . eqCls)) .
  IntMap.toList .
  flip (foldl' (finish dag)) [0.. rootIdx -1] .
  foldl' (finish dag) dagInfo0 .
  filter (ifAux1 Dag.dkIsFun dag) $ [0.. rootIdx -1] 
  where
    dagInfo0 :: DagInfo
    dagInfo0 = flip setLink (lft, rgt) . dagInfoDefault $ rootIdx
    [lft, rgt] = Dag.dkGetSon . (IntMap.!) dag $ rootIdx
      

finish :: Dag -> DagInfo -> Int -> DagInfo
finish dag dagInfo0 r = 
  case isFinished $ (IntMap.!) dagInfo0 r of
    -- already processed
    True ->  dagInfo0
    -- z2 True 
    False ->
      setFinished r .
      procStack [r] .
      snd $ setEqCls dagInfo0 r r
  where
    procStack :: [Int] -> DagInfo -> DagInfo
    procStack [] dagInfo1 = dagInfo1
    procStack (s:stackS) dagInfo1 =
        uncurry procStack .
        second (setFinished s) .
        second procSons .
        procLinks s stackS .
        callPar $
        homogenous
      where
        -- create unidirected edges in cprrespondin sons of s and r
        procSons :: DagInfo -> DagInfo
        procSons dagInfo2 =
          -- if s is a function, r must be a function
          if ifAux1 dkIsFun dag s
          then 
            foldl' setLink dagInfo2 .
            uncurry zip .
            both (Dag.dkGetSon . (IntMap.!) dag) $ (s,r)
          else
            dagInfo2

        -- apply finsih to fathers of fst
        callPar :: DagInfo -> DagInfo
        callPar dagInfo2 =
          foldl' (finish dag) dagInfo2 $ Dag.dkGetPar $ (IntMap.!) dag s
        -- Check if curKnot and fst are Functions with a different Symbol
        homogenous :: DagInfo
        homogenous = 
          if ifAux1 dkIsFun dag s && -- if s is Fun, a must be Fun
             ifAux2 (\x y -> Dag.dkGetVal x /= Dag.dkGetVal y) r s dag
          then error "assert_failed: exception no uni"
          else dagInfo1
     -- process links of s,  add r to eqCls and linked Knots to Stack 
    procLinks :: Int -> [Int] -> DagInfo -> ([Int], DagInfo)
    procLinks s stkSin dagInfo1 =
      foldl' aux (stkSin, dagInfo1) . linkedKnots $ (IntMap.!) dagInfo1 s
      where
        aux :: ([Int], DagInfo) -> Int -> ([Int], DagInfo)
        aux input@(stkS, dagInfo2) link =
          case setEqCls dagInfo2 link r of
            -- no update
            (False, _) -> input
            -- eqCls has been updated, linked knot of s is pushed on stack
            (True, dagInfo3) -> ((link:stkS), dagInfo3)

-- applies Function to IntMap element
ifAux1 :: (x -> Bool) -> IntMap.IntMap x -> Int -> Bool
ifAux1 fun intmap knot = fun $(IntMap.!) intmap knot

-- applies Function to two IntMap elements
ifAux2 :: (x -> x -> Bool) -> Int -> Int -> IntMap.IntMap x -> Bool
ifAux2 fun knot1 knot2 intmap = fun ((IntMap.!) intmap knot1) $ (IntMap.!) intmap knot2

unMaybe :: Maybe Int -> Int
unMaybe (Just num) = num
unMaybe Nothing = error "encountered Maybe.Nothing"
