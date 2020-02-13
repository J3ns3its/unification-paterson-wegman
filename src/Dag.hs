{-# LANGUAGE DeriveGeneric #-} -- required for instance NFData RExpr
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
module Dag(
  Dag(..),
  makeDot,
  makeDag
  ) where

import IUnify

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import Data.List(foldl')
  --import qualified Control.Monad.Trans.State.Strict as State

import Control.Monad
import Control.Monad.ST                      as ST
import qualified Data.Vector                 as VB
import qualified Data.Vector.Mutable         as VBM
import qualified Data.Vector.Unboxed         as V
import qualified Data.Vector.Unboxed.Mutable as VM
import Data.Bits
import Data.List

data Dag = Dag (TermMap, ParMap)
  deriving (Eq, Show, Generic)
--instance NFData Dag

-- Parents Map conains List of Parent Dagindices for each Var and Fun
type ParMap = VB.Vector [Int]

-- indices 0 to nVar-1 are not used, Variables dont have children or values
type TermMap = VB.Vector XTerm


-- ****************************************************************************

-- applies dagidx of every function to its children
getParentNodes :: TermMap -> Int -> Int -> ParMap
getParentNodes termMap nVar nTerm = ST.runST $ do
  pNodesM <- VBM.replicate (nVar + nTerm + 1) []
  VB.imapM_ (aux pNodesM) termMap
  pNodesF <- VB.unsafeFreeze pNodesM
  return pNodesF
  where
    -- aux :: forall s . VBM.MVector s [Int] -> Int -> RExpr -> ST.ST s ()
    aux pNodes idx (XTerm _ childS) =
      -- var are ignored as they dont have children
      -- rootknot parent info isnt applied
      if idx < nVar || idx == (nVar + nTerm) 
      then return ()
      else do
        mapM_ (VBM.modify pNodes (idx:)) childS
        return ()
            
-- (nextNum, [sons], dag, varMap)
type MakeCtx = (Int, [Int])

-- Returns reduced dag and number of root knot.
-- No undirected edges are added.
makeDag :: (IExpr, IExpr) -> Int -> Int -> Dag
-- parentpointer to the rootknot is deleted in the finished dag
makeDag (exprA, exprB) nVar nTerm = ST.runST $ do
  termMap <- VBM.replicate lenTM (XTerm (-1) [])
   -- rootknot is added, allows easier traversation of the two expr
  (maxNum, _) <- makeDagAux termMap (nVar, []) (IFunc (nVar + nTerm) [exprA, exprB])
  let x = if maxNum == lenTM    then undefined    else error ("termMap should be length: " ++ show lenTM ++ " but ist length: " ++ show maxNum)
  termMapF <- VB.unsafeFreeze termMap
  let pNodes = getParentNodes termMapF nVar nTerm
  return $ Dag (termMapF,pNodes)
  where 
    lenTM = nVar + nTerm + 1

-- input: IExpr (next free Fun number,
-- sibling list containing knots which have the same parent as this IExpr, termMap)
-- ReturnValue:
-- (nextNum, thisKnotNumber (must be a List with one element), termMap)
makeDagAux :: forall s . VBM.MVector s XTerm -> MakeCtx -> IExpr -> ST s MakeCtx 
makeDagAux _ (nexNum, siblings) (IVar varNum) =
  return (nexNum, (varNum:siblings))
makeDagAux termMap (nexNum, siblings) (IFunc funNum []) = do
  VBM.write termMap nexNum (XTerm funNum [])
  return (nexNum +1, (nexNum:siblings))   
makeDagAux termMap (nexNum, siblings) (IFunc funNum sonS) = do
  -- call makeDagAux on Parameters to get all Son indices
  (thisNum, sonNum) <- foldM (makeDagAux termMap) (nexNum, []) sonS
  VBM.write termMap thisNum (XTerm funNum sonNum)
  return (thisNum +1, (thisNum:siblings))






-- ****************************************************************************

-- genereates dot file contents to display dag
makeDot :: Int -> Dag -> String
makeDot nVar (Dag (termMap, _))  =
  strHead ++ (concat.VB.toList.VB.imap (makeDotKnot nVar) $ termMap) ++ "}"
  where
    strHead = "digraph G {\n// if the value of the attribute \"ordering\" is \"in\", then the inedges of a\n// node must appear left-to-right in the same order in which they are defined\n// in the input.\n node [ordering= \"out\"]\n node [shape=none, height=0.25, fixedsize=\"true\"]\n"

makeDotKnot :: Int -> Int -> XTerm -> String
makeDotKnot nVar idx (XTerm name sonS) =
  if idx < nVar
  then num ++ " [label=\"" ++ num ++ ":" ++ show idx ++ "\"]\n\n"
  else num ++ " [label=\"" ++ num ++ ":" ++ show name ++ "\"]\n"  ++
       (concat $ zipWith aux [0..] sonS) ++ "\n"
  where
    num = show idx
    aux :: Int -> Int -> String
    aux sonIdx sonNum = num ++ " -> " ++ show sonNum ++
      "[label=\"" ++ show sonIdx ++ "\"]\n"


