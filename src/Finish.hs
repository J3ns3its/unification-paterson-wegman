{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
module Finish (
  finishMain,
  VarMap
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
finishMain nVar dag@(Dag (termMap, _)) = ST.runST $ do
  -- Initiate Infodata Mutable Vectors
  varMap  <- VBM.replicate (lenTM) Nothing
  finMap  <- VBM.replicate (lenTM) False
  linkMap <- VBM.replicate (lenTM) []
  -- lft, rgt are the roots of the two expr trees
  let [lft, rgt] = termGetSon . (VB.!) termMap $ lenTM -nVar
  setLink linkMap (lft, rgt) -- Creates undirected edge between the two roots
  -- call finish first for Func Knots expcept dummy root knot
  
  ordVar <- foldM (finish (varMap, finMap, linkMap) nVar dag) [] [(lenTM-1),(lenTM-2)..0]
  
  varMapF <- VB.unsafeFreeze $ VBM.take nVar varMap
  return (ordVar, varMapF)
  where
    lenTM = nVar + VB.length termMap - 1
      

finish :: forall s . (VBM.MVector s (Maybe Int), VBM.MVector s Bool,
          VBM.MVector s [Int]) -> Int -> Dag -> OrdVar -> Int -> ST s (OrdVar)
finish infoData0@(varMap0, finMap0, _) nVar
       dag@(Dag (termMap, parMap)) ordVar0 r = do
  rFin <- (VBM.unsafeRead) finMap0 r
  if rFin -- already processed
  then return  ordVar0 
  else do
      setEqCls' varMap0 r r
      retVal <- procStack infoData0 [r] ordVar0
      VBM.write finMap0 r True -- r must be set Finished here
      return retVal
  where
    procStack :: forall s . (VBM.MVector s (Maybe Int), VBM.MVector s Bool,
                 VBM.MVector s [Int]) -> [Int] -> OrdVar -> ST s OrdVar
    procStack _ [] ordVar1 = return $ ordVar1
    procStack infoData1@(varMap1, finMap1, linkMap1) (s:stackS) ordVar1 = do
      homogenous
      ordVar2 <- callPar
      stackOut <- procLinks
      ordVarOut <- procRes linkMap1 finMap1 ordVar2
      procStack infoData1 stackOut ordVarOut -- call procStack for new stack content
      where
        -- apply finish to fathers of s
        callPar = foldM (finish infoData1 nVar dag) ordVar1 $ (VB.!) parMap s
        procLinks = foldM (procLinkAux varMap1) stackS =<< VBM.read linkMap1 s
        -- process s itself
        procRes :: forall s .
          VBM.MVector s [Int] -> VBM.MVector s Bool -> OrdVar ->  ST s OrdVar
        procRes linkMap2 finMap2 ordVar3 = 
          -- if s is a function, r must be a function
          case (s == r, s >= nVar) of
        -- r musn't be set Finished here 
          (True, _) -> return ordVar3
        -- s is fun -> create unidirected edges in coresponding sons of s and ra
          (False, True) -> do 
            let sonPairS  = uncurry zip . both (termGetSon . idxTermMap) $ (s,r)
            mapM_ (setLink linkMap2) sonPairS
            VBM.write finMap2 s True 
            return ordVar3
        -- s is var; add s to ordVar
          (False, False) -> do
            VBM.write finMap2 s True  
            return (s:ordVar3)
        -- Check, error if curKnot and fst are Functions with a different Symbol
        homogenous :: ST s ()
        homogenous = 
          if s >= nVar && -- if s is Fun, a must be Fun
          ((termGetName . idxTermMap $ s )  /=
          (termGetName .  idxTermMap $ r ))
          then error "no unificator: homogenous check failed"
          else return ()
    -- process link of s, add r to eqCls and linked Knot to Stack 
    procLinkAux :: forall s . VBM.MVector s (Maybe Int) -> [Int] -> Int -> ST s [Int]
    procLinkAux varMap2 stkS link = do
      linkFin <- (VBM.read) varMap2 link
      if (Just r) == linkFin
      then return stkS -- no update
      else do
        setEqCls' varMap2 link r
        return $ ((link:stkS))
    idxTermMap :: Int -> XTerm
    idxTermMap idx = (VB.!) termMap $ idx - nVar

-- ****************************************************************************
-- auxilary Functions

-- Error if EquCls is not Null
-- updates OrdVar if new Equivalence Class is set
setEqCls' :: forall s . VBM.MVector s (Maybe Int) -> Int -> Int -> ST s ()
setEqCls' varMap idx eqClsIn = do
  idxEq <- (VBM.read) varMap idx
  case idxEq of
   (Just _) ->
     return $ error $ "setEqCls': no unificator: Pointer of " ++ show idx ++  " is not Null."
   Nothing -> do 
     -- new eqCls is added for knot
     VBM.write varMap idx (Just eqClsIn)
     return $ ()

-- creates undirected edges in both knots between each other
setLink :: forall s .  VBM.MVector s [Int] -> (Int, Int) -> ST s ()
setLink linkMap (k1, k2) = do {aux k1 k2; aux k2 k1; return ()}
  where
    aux k1 k2 = VBM.modify linkMap (k2:) k1-- adds edge in knot 1 to knot 2



