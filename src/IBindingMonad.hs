module IBindingMonad where

import Control.Monad.State
import Data.Tuple (swap)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Control.Monad.ST                      as ST
import qualified Data.Vector                 as VB
import qualified Data.Vector.Mutable         as VBM


-- ****************************************************************************
--state :: (s -> (a, s)) -> m a
--type State s = StateT s Identity
--StateT (s -> m (a, s))
-- monad
type IBindingMonad s v a = State (IBindingState s v) a

-- (Next Symbol No, symbolMap, next Var No, varMap)
type IBindingState s v = (Int, Map s Int, Int, Map v Int)
-- type IBindingState v = VB.Vector v

--IBindingStateEmpty :: IBindingstate s v
--IBindingStateEmpty = (0, Map.Empty, 0, Map.Empty)
ibs_nVar :: IBindingState s v -> Int
ibs_nVar (_, _, nVar, _) = nVar
ibs_varMap :: IBindingState s v -> Map v Int
ibs_varMap (_, _, _, varMap) = varMap
ibs_symbolMap :: IBindingState s v -> Map s Int
ibs_symbolMap (_, symbolMap, _, _) = symbolMap

makeInversVarMap :: (IBindingState s v) -> (Int -> v)
makeInversVarMap (_, _, _, varMap) = (vec VB.!)
  where
    vec = ST.runST $ do
      vecM <- VBM.unsafeNew $ Map.size varMap
      mapM_ (\(v, i) -> VBM.unsafeWrite vecM i v) $ Map.toList varMap
      VB.unsafeFreeze vecM
      
makeInversSymbolMap :: (IBindingState s v) -> (Int -> s)
makeInversSymbolMap (_, symMap, _, _) = (vec VB.!)
  where
    vec = ST.runST $ do
      vecM <- VBM.unsafeNew $ Map.size symMap
      mapM_ (\(s, i) -> VBM.unsafeWrite vecM i s) $ Map.toList symMap
      VB.unsafeFreeze vecM
 

getVarNo :: (Show v,Ord v) => v -> (IBindingMonad s v) Int
getVarNo varName = state $ \s@(nextSymNo, symMap, nextVarNo, varMap) ->
  case Map.insertLookupWithKey (\_ _ oldV -> oldV) varName nextVarNo varMap of
    (Nothing, varMap') -> (nextVarNo,
                          (nextSymNo, symMap, nextVarNo + 1, varMap'))
    -- Entry does already exist:
    (Just varNo, _) -> (varNo, s)

getSymbolNo :: (Show s, Ord s) => s -> State (IBindingState s v) Int
getSymbolNo symName =
-- if trace ("getSymNo Symname: " ++ show symName) False then undefined else
  state $ \s@(nextSymNo, symMap, nextVarNo, varMap) ->
  case Map.insertLookupWithKey (\_ _ oldV -> oldV) symName nextSymNo symMap of
    (Nothing, symMap') -> (nextSymNo,
                          (nextSymNo + 1, symMap', nextVarNo, varMap))
    -- Entry does already exist:
    (Just symNo, _) -> (symNo, s)
