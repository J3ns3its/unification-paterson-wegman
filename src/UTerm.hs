{-# LANGUAGE MultiParamTypeClasses, DeriveGeneric #-}
-- enable String as argument to instance Unifiable.. String.
{-# LANGUAGE TypeSynonymInstances, FlexibleInstances #-}

module UTerm (
  UTerm(..),
  Unifiable(..),
  utUnify,
  utUnifyOs
)where

import GHC.Generics (Generic1) -- to make instance Foldable.. for MyFun
import Data.Foldable(toList)
import Control.Monad.State
import Data.Either.Combinators
import qualified Data.Map.Strict as Map

import IUnify
import IBindingMonad

-- Richard Bird:
cross :: (a -> c, b -> d) -> (a, b) -> (c, d)
cross (f, g) (x, y) = (f x, g y)


-- ****************************************************************************
-- | s and v are the types of the function and variable symbol respectivly. 
-- t is a foldable type containing the function node parameters.
data UTerm t s v 
    = UVar !v 
    | UTerm !s (t (UTerm t s v)) 
  deriving (Generic1)

-- |User must implement instances for the functions 'getChilds', 'getSym' and
-- 'makeUTerm' to use UTerm.
class (Foldable t, -- required for toList
       Eq s, Ord s, Show s, -- Identifier for Function
       Eq v, Ord v, Show v) -- Identifier for Variable
      => Unifiable t s v where
  getChilds :: (UTerm t s v) -> [(UTerm t s v)]  -- ^ Returns the list of 
  -- children (parameter) nodes from a UTerm.
  getSym    :: (UTerm t s v) -> Either s v -- ^ Returns the symbol of a UTerm as
  -- 'Left' s for a function symbol and 'Right' v for variable symbol.
  makeUTerm   :: (s,[(UTerm t s v)]) -> (UTerm t s v) -- ^ Constructor of UTerm
  -- function node
  
instance Unifiable t s v => Show (UTerm t s v) where 
  show (UVar var) = "UVar" ++ show var
  show (UTerm fun trav) = "UFun" ++ show fun ++ show (toList trav)

-- |UTerm ordered substitution.
type UTOs t s v  = [(v, UTerm t s v)]

-- |UTerm non-ordered substitution.
type UTNos t s v = [(v, UTerm t s v)]


-- ****************************************************************************
-- |Computes non-ordered substitution for two UTerms.
utUnify :: (Unifiable t s v) => UTerm t s v -> UTerm t s v
        -> Either String (UTNos t s v)
utUnify termA termB =
  let ((iTermA,iTermB),bindState) =
        flip runState (0, Map.empty, 0 ,Map.empty) $ do 
        iA <- uTermToITerm termA
        iB <- uTermToITerm termB
        return (iA,iB)
      invSymMap = makeInversSymbolMap bindState
      invVarMap = makeInversVarMap bindState
  in mapRight
     (zip (map invVarMap [0..]). (map (iTermToUTerm (invSymMap,invVarMap))) .
      toList  . ixNosToINos . iPostProcess) .
     iUnify (ibs_nV bindState) iTermA $ iTermB

-- |Computes ordered substitution for two UTerms.
utUnifyOs :: (Unifiable t s v) => UTerm t s v -> UTerm t s v
           -> Either String (UTOs t s v)
utUnifyOs termA termB =
  let ((iTermA,iTermB),bindState) =
        flip runState (0, Map.empty, 0 ,Map.empty) $ do 
        iA <- uTermToITerm termA
        iB <- uTermToITerm termB
        return (iA,iB)
      invSymMap = makeInversSymbolMap bindState
      invVarMap = makeInversVarMap bindState
  in mapRight
     (map (cross (invVarMap, iTermToUTerm (invSymMap,invVarMap))) . ixOsToIOs) .
     iUnify (ibs_nV bindState) iTermA $ iTermB

     
uTermToITerm :: (Unifiable t s v) => (UTerm t s v)
  -> (IBindingMonad s v) (ITerm)
uTermToITerm uTerm =
  case getSym uTerm of
    Left symName -> do
      symSon <- mapM uTermToITerm . toList . getChilds $ uTerm
      getSymbolNo symName >>= return . (flip IFunc symSon)
    Right varName -> getVarNo varName >>= return . IVar

iTermToUTerm :: (Unifiable t s v) => ((Int -> s), (Int -> v)) -> ITerm
             -> (UTerm t s v)
iTermToUTerm (_, varMap) (IVar varNum) = UVar $ varMap varNum
iTermToUTerm mapIn@(symMap,_) (IFunc funNum sonS) =
  makeUTerm (symMap funNum,map (iTermToUTerm mapIn) $ sonS)

