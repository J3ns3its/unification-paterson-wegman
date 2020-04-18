{-# LANGUAGE MultiParamTypeClasses, DeriveGeneric #-}
{-# LANGUAGE TypeSynonymInstances, FlexibleInstances #-} -- enable String as argument to instance Unifiable.. String.
module UTerm (
  UTerm(..),
  Unifiable(..),  
  utUnify,
  cross
)where

import GHC.Generics (Generic1) -- to make instance Foldable.. for MyFun
import Data.Foldable(toList)

import Control.Monad.State
import Data.Either.Combinators
--import Data.Tuple.Extra (both)
import qualified Data.Map.Strict as Map
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap

import IUnify
import IBindingMonad

-- Richard Bird:
cross :: (a -> c, b -> d) -> (a, b) -> (c, d)
cross (f, g) (x, y) = (f x, g y)


-- ****************************************************************************
-- UTerm
data UTerm t s v 
    = UVar !v
    | UTerm !s (t (UTerm t s v))
  deriving ( Generic1)

class (Foldable t, -- required for toList
       Eq s, Ord s, Show s, -- Identifier for Function
       Eq v, Ord v, Show v) -- Identifier for Variable
      => Unifiable t s v where
  getChilds :: (UTerm t s v) -> [(UTerm t s v)]
  getSym    :: (UTerm t s v) -> Either s v
  makeFun   :: (s,[(UTerm t s v)]) -> (UTerm t s v) 
  
instance Unifiable t s v => Show (UTerm t s v) where 
  show (UVar var) = "UVar" ++ show var
  show (UTerm fun trav) = "UFun" ++ show fun ++ show (toList trav)

type UTOrdSub t s v = [(v, UTerm t s v)]


-- ****************************************************************************
utUnify :: (Unifiable t s v) => UTerm t s v -> UTerm t s v
        -> Either String (UTOrdSub t s v)
utUnify termA termB =
  let ((iExprA,iExprB),bindState) =
        flip runState (0, Map.empty, 0 ,Map.empty) $ do 
        iA <- uTermToIExpr termA
        iB <- uTermToIExpr termB
        return (iA,iB)
      invSymMap = makeInversSymbolMap bindState
      invVarMap = makeInversVarMap bindState
  in mapRight
     (map $ cross (intToUSub invVarMap, iExprToUTerm (invSymMap,invVarMap))) . 
     mapRight ixOrdSubToI . iunify (ibs_nVar bindState) iExprA $ iExprB
     
uTermToIExpr :: (Unifiable t s v) => (UTerm t s v)
  -> (IBindingMonad s v) (IExpr)
uTermToIExpr uTerm =
  case getSym uTerm of
    Left symName -> do
      symSon <- mapM uTermToIExpr . toList . getChilds $ uTerm
      getSymbolNo symName >>= return . (flip IFunc symSon)
    Right varName -> getVarNo varName >>= return . IVar

--intToUSub :: (Unifiable t s v) => (IntMap s) -> Int -> s
intToUSub varMap varNum = (IntMap.!) varMap varNum

iExprToUTerm :: (Unifiable t s v) => (IntMap s, IntMap v) -> IExpr
             -> (UTerm t s v)
iExprToUTerm (_, varMap) (IVar varNum) = UVar $ (IntMap.!) varMap varNum
iExprToUTerm mapIn@(symMap,_) (IFunc funNum sonS) =
  makeFun ((IntMap.!) symMap funNum,map (iExprToUTerm mapIn) $ sonS)

{-
type UTNonOrdSub t s v = [(v, UTerm t s v)]

-- First Element are Sub from v to Either a Variable or a Pointer to Function
-- second Element is list of Function Idx and the Function itself
data SharedSub s v = SharedSub ([(v, XExpr s v)], [(Int, XExpr s v)])

unifyShared :: Unifiable t s v => ((UTerm t s v),(UTerm t s v)) -> Either String (SharedSub s v)
unifyShared = undefined

unifyNonOrd :: Unifiable t s v => ((UTerm t s v),(UTerm t s v)) -> Either String (NonOrdSub t s v)
unifyNonOrd = undefined

applyOrdSub :: Unifiable t s v => (UTerm t s v) -> OrdSub t s v -> UTerm t s v
applyOrdSub = undefined

applyNonOrd :: Unifiable t s v => (UTerm t s v) -> NonOrdSub t s v -> UTerm t s v
applyNonOrd = undefined

applyShared :: Unifiable t s v => [(UTerm t s v)] -> SharedSub  s v -> [(UTerm t s v)]
applyShared = undefined

-}
