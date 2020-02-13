{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
module Finish (
  finishMain
  )where

import Debug.Trace

import Dag
import IUnify
import Data.Maybe
import Data.Tuple.Extra(both, second)
import Data.List(foldl')
import Data.Either.Combinators
import Control.Monad
import qualified Data.IntMap.Strict as IntMap

import Control.Monad
import Control.Monad.ST                      as ST
import qualified Data.Vector                 as VB
import qualified Data.Vector.Mutable         as VBM
import qualified Data.Vector.Unboxed         as V
import qualified Data.Vector.Unboxed.Mutable as VM


-- ****************************************************************************
-- Types
-- ****************************************************************************

-- Marks knot 'knot' as finished.
-- Note: setFinished is always called after setEqCls was called. Thus there
-- is no need here to check for non-existing knot entries in the dagInfo.
type FinishMap = VB.Vector Bool

-- Undirected edged of Dagknot
type LinkMap = VB.Vector [Int]

-- Eqivalence class
type VarMap = VB.Vector (Maybe Int)

-- order in which substituitons have been found
-- only setEqCls can add to this type
type OrdVar = [Int]


-- ****************************************************************************
-- Boiler plate  
-- ****************************************************************************

finishMain :: Int -> Dag -> (OrdVar, VarMap)
finishMain nVar dag@(Dag (termMap, parMap)) = ST.runST $ do
  
  -- Initiate Infodata Mutable Vectors
  varMap  <- VBM.replicate lenTM Nothing
  finMap  <- VBM.replicate lenTM False
  linkMap <- VBM.replicate lenTM []
  -- lft, rgt are the roots of the two expr trees
  let [lft, rgt] = termGetSon . (VB.!) termMap $ lenTM -1
  setLink linkMap (lft, rgt) -- Creates undirected edge between the two roots

--  _ <- trace ("finishMainInfo :" ++ show (VBM.toList linkMap)) $ return ()
  -- call finish first for Func Knots; length -2 as rootidx is not traversed
  ordVar <- foldM (finish (varMap, finMap, linkMap) nVar dag) [] $ reverse [0..(lenTM-2)]  
  varMapF <- VB.unsafeFreeze varMap
  return (ordVar, varMapF)
  where
    lenTM = VB.length termMap
      

finish :: forall s . (VBM.MVector s (Maybe Int), VBM.MVector s Bool, VBM.MVector s [Int]) ->
       Int -> Dag -> OrdVar -> Int -> ST s (OrdVar)
finish infoData0@(varMap0, finMap0, _) nVar dag@(Dag (termMap, parMap)) ordVar0 r = do
  rFin <- (VBM.unsafeRead) finMap0 r
  if
--    (trace ("finish " ++ show r ++ " ; OrdVar: " ++ show ordVar0 ++ "\n") False) ||
    rFin
    -- already processed
  then return  ordVar0
    -- z2 True 
  else do
      -- r must be set Finished here
      retVal <- procStack infoData0 [r] =<< setEqCls' varMap0 ordVar0 r r
      VBM.write finMap0 r True
      return retVal
  where
--    procStack :: forall s . (VBM.MVector s (Maybe Int), VBM.MVector s Bool, VBM.MVector s [Int]) -> [Int] -> OrdVar -> ST s OrdVar
    procStack _ [] ordVar1 = return $ ordVar1
    procStack infoData1@(varMap1, finMap1, linkMap1) (s:stackS) ordVar1 = do
--      homogenous >>

      (stackOut, ordVarOut) <- procLinks =<< callPar
      procSons linkMap1
      case s == r of
        -- r musn't be set Finished here 
        True  -> return ()
        False -> VBM.write finMap1 s True 
        -- call procStack for new found stack contend
      procStack infoData1 stackOut ordVarOut 
      where
        -- apply finish to fathers of s
        --  ordVar
        callPar = foldM (finish infoData1 nVar dag) ordVar1 $ (VB.!) parMap s
        -- (stack, ordVar)
        procLinks ordVarIn = foldM (procLinkAux varMap1) (stackS, ordVarIn) =<< VBM.read linkMap1 s



        -- create unidirected edges in coresponding sons of s and r
        procSons :: forall s . VBM.MVector s [Int] -> ST s ()
        procSons linkMap2 =
          -- if s is a function, r must be a function
          if (s /= r && s >= nVar)
          then do 
            let sonPairS  = uncurry zip . both (termGetSon . (VB.!) termMap) $ (s,r)
            mapM_ (setLink linkMap2) sonPairS
            return ()
          else
            return ()
        -- Check, error if curKnot and fst are Functions with a different Symbol
        homogenous :: ST s ()
        homogenous = 
          if s >= nVar && -- if s is Fun, a must be Fun
          ((termGetName . (VB.!) termMap $ s)  /=
          (termGetName . (VB.!) termMap $ r))
          then error "no unificator: homogenous check failed"
          else return ()
    -- process link of s, add r to eqCls and linked Knots to Stack 
    procLinkAux :: forall s . VBM.MVector s (Maybe Int) -> ([Int], OrdVar) -> Int -> ST s (([Int], OrdVar))
    procLinkAux varMap2 inp@(stkS, ordVar2) link = do
      linkFin <- (VBM.read) varMap2 link
      if (Just r) == linkFin
      then return $ inp -- no update
      else do
        ordVar3 <- setEqCls' varMap2 ordVar2 link r
        -- updates eqCls, linked knot of s is pushed on stack
        return $ ((link:stkS), ordVar3)


-- ****************************************************************************
-- auxilary Functions

-- Error if EquCls is not Null
-- updates OrdVar if new Equivalence Class is set
setEqCls' :: forall s . VBM.MVector s (Maybe Int) -> OrdVar -> Int -> Int -> ST s (OrdVar)
setEqCls' varMap ordVar idx eqClsIn = do
  idxEq <- (VBM.read) varMap idx
  case idxEq of
   (Just _) ->
     return $ error $ "setEqCls': no unificator: Pointer of " ++ show idx ++  " is not Null."
   Nothing -> do 
     -- new eqCls is added for knot
     VBM.write varMap idx (Just eqClsIn)
     return $ (idx:ordVar)

-- creates undirected edges in both knots between each other
setLink :: forall s .  VBM.MVector s [Int] -> (Int, Int) -> ST s ()
setLink linkMap (k1, k2) = do {aux k1 k2; aux k2 k1; return ()}
  where
    aux k1 k2 = VBM.modify linkMap (k2:) k1-- adds edge in knot 1 to knot 2



