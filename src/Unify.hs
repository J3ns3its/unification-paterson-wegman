{-# LANGUAGE MultiParamTypeClasses, DeriveFunctor, DeriveFoldable, DeriveTraversable, DeriveGeneric #-}
{-# LANGUAGE TypeSynonymInstances, FlexibleInstances #-} -- enable String as argument to instance Unifiable.. String.
module Unify (
  UTerm(..),
  IExpr(..),
  SExpr(..),
  sExprToUTerm,
  uTermToSExpr,
  utUnify
)where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import qualified Data.Hashable as Hash
import GHC.Generics (Generic1) -- to make instance Foldable.. for MyFun
import Data.Foldable(toList)

import Control.Monad.State
import Data.Either.Combinators
import Data.Tuple (swap)
import Data.Tuple.Extra (both)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Debug.Trace

import IUnify

-- Richard Bird:
cross :: (a -> c, b -> d) -> (a, b) -> (c, d)
cross (f, g) (x, y) = (f x, g y)

-- ****************************************************************************
-- SExpr
data SExpr = Var String | Fun String [SExpr]
  deriving (Eq, Generic)
instance NFData SExpr

instance Show SExpr where
  show (Var str) =
    str
  show (Fun str exprS) = str ++ "(" ++ aux exprS ++ ")"
    where
      aux :: [SExpr] -> String
      aux (expr:exprS1@(_:_)) = show expr ++ ", " ++ aux exprS1
      aux [expr] = show expr
      aux [] = ""

-- ****************************************************************************
--state :: (s -> (a, s)) -> m a
--type State s = StateT s Identity
--StateT (s -> m (a, s))
-- monad
type IBindingMonad s v a = State (IBindingState s v) a

-- (Next Symbol No, symbolMap, next Var No, varMap)
type IBindingState s v = (Int, Map s Int, Int, Map v Int)

--IBindingStateEmpty :: IBindingstate s v
--IBindingStateEmpty = (0, Map.Empty, 0, Map.Empty)
ibs_nVar :: IBindingState s v -> Int
ibs_nVar (_, _, nVar, _) = nVar
ibs_varMap :: IBindingState s v -> Map v Int
ibs_varMap (_, _, _, varMap) = varMap
ibs_symbolMap :: IBindingState s v -> Map s Int
ibs_symbolMap (_, symbolMap, _, _) = symbolMap

makeInversVarMap :: (IBindingState s v) -> IntMap v
makeInversVarMap = IntMap.fromList . map swap . Map.toAscList . ibs_varMap

makeInversSymbolMap :: (IBindingState s v) -> IntMap s
makeInversSymbolMap = IntMap.fromList . map swap . Map.toAscList . ibs_symbolMap

getVarNo :: (Show v,Ord v) => v -> (IBindingMonad s v) Int
getVarNo varName = state $ \s@(nextSymNo, symMap, nextVarNo, varMap) ->
  case Map.insertLookupWithKey (\_ _ oldValue -> oldValue) varName nextVarNo varMap of
    (Nothing, varMap') -> (nextVarNo,
                          (nextSymNo, symMap, nextVarNo + 1, varMap'))
    -- Entry does already exist:
    (Just varNo, _) -> (varNo, s)

getSymbolNo :: (Show s, Ord s) => s -> State (IBindingState s v) Int
getSymbolNo symName =
-- if trace ("getSymNo Symname: " ++ show symName) False then undefined else
  state $ \s@(nextSymNo, symMap, nextVarNo, varMap) ->
  case Map.insertLookupWithKey (\_ _ oldValue -> oldValue) symName nextSymNo symMap of
    (Nothing, symMap') -> (nextSymNo,
                          (nextSymNo + 1, symMap', nextVarNo, varMap))
    -- Entry does already exist:
    (Just symNo, _) -> (symNo, s)

-- ****************************************************************************
-- UTerm
data UTerm t s v 
    = UVar !v
    | UTerm !s (t (UTerm t s v))
  deriving (Functor, Foldable, Traversable, Generic1)

class (Foldable t,
       Eq s, Ord s, Show s, -- Identifier for Function
       Eq v, Ord v, Show v) -- Identifier for Variable
      => Unifiable t s v where
  getChilds :: (UTerm t s v) -> [(UTerm t s v)]
  getSym    :: (UTerm t s v) -> Either s v
  makeFun   :: (s,[(UTerm t s v)]) -> (UTerm t s v) 
  
instance Unifiable t s v => Show (UTerm t s v) where 
  show (UVar var) = "UVar" ++ show var
  show uIn@(UTerm fun trav) = "UFun" ++ show fun ++ show (toList trav)

type UTOrdSub t s v = [(v, UTerm t s v)]


-- ****************************************************************************
-- UTerm to IExpr
--unify :: (Unifiable t s v) => (UTerm t s v, UTerm t s v) -> (UTerm t s v, UTerm t s v)

utUnify :: (Unifiable t s v) => (UTerm t s v, UTerm t s v)
  -> Either String (UTOrdSub t s v)
utUnify (termA, termB) =
  let ((iExprA,iExprB),bindState) =
        flip runState (0, Map.empty, 0 ,Map.empty) $ do 
        iA <- uTermToIExpr termA
        iB <- uTermToIExpr termB
        return (iA,iB)
      invSymMap = makeInversSymbolMap bindState
      invVarMap = makeInversVarMap bindState
  in mapRight (map $ cross (intToUSub invVarMap, iExprToUTerm (invSymMap,invVarMap))) . 
     mapRight ixOrdSubToI . iunify (ibs_nVar bindState) $ (iExprA ,iExprB)
     
uTermToIExpr :: (Unifiable t s v) => (UTerm t s v) -> (IBindingMonad s v) (IExpr)
uTermToIExpr uTerm =
-- if trace ("uTermToIExpr uTerm: " ++ (show (getSym uTerm)) ++ " sons: " ++ (show $ getChilds uTerm)) False then undefined else 
  case getSym uTerm of
    Left symName -> do
      symSon <- mapM uTermToIExpr . toList . getChilds $ uTerm
      getSymbolNo symName >>= return . (flip IFunc symSon)
    Right varName -> getVarNo varName >>= return . IVar

--intToUSub :: (Unifiable t s v) => (IntMap s) -> Int -> s
intToUSub varMap varNum = (IntMap.!) varMap varNum

iExprToUTerm :: (Unifiable t s v) => (IntMap s, IntMap v) -> IExpr -> (UTerm t s v)
iExprToUTerm (_, varMap) (IVar varNum) = UVar $ (IntMap.!) varMap varNum
iExprToUTerm mapIn@(symMap,_) (IFunc funNum sonS) =
  makeFun ((IntMap.!) symMap funNum,map (iExprToUTerm mapIn) $ sonS)

-- ****************************************************************************
-- sexpr implementation of UTerm
data UFun a = UFun [a]
  deriving (Foldable, Generic1)
  
instance (Show a) => Show (UFun a) where
  show (UFun ls) = show ls

instance  Unifiable UFun String String where
  getChilds (UTerm _ (UFun childS))  = childS
  getChilds (UVar _) = error "called getChilds for UVar"
  getSym (UTerm funName _) = Left funName
  getSym (UVar varName) = Right varName
  makeFun (funName, uTermS) = UTerm funName $ UFun uTermS

sExprToUTerm :: SExpr -> UTerm UFun String String
sExprToUTerm (Fun funName sonS) = UTerm funName $ UFun $ map sExprToUTerm sonS
sExprToUTerm (Var varName) = UVar varName

uTermToSExpr :: (UTerm UFun String String) -> SExpr
uTermToSExpr uTerm =
  case getSym uTerm of
    Right varName -> Var varName
    Left funName -> Fun funName $ map uTermToSExpr $ getChilds uTerm

-- ****************************************************************************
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
