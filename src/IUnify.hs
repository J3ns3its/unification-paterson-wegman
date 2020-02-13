module IUnify (
  IExpr(..),
  IOrdSubs(..),
  XTerm(..),
  iunify,
  termGetName,
  termGetSon
  ) where

import qualified Control.Monad.ST as ST

import qualified Data.Vector                 as VB
import qualified Data.Vector.Mutable         as VBM
import qualified Data.Vector.Unboxed         as V
import qualified Data.Vector.Unboxed.Mutable as VM

-- Var Int must be in the Range of 0 to n, Func Int from n+1 to m
data IExpr = IVar !Int
           | IFunc !Int [IExpr]
           deriving (Eq, Show)

data XTerm = XTerm Int [Int]
  deriving (Eq, Show)

termGetSon :: XTerm -> [Int]
termGetSon (XTerm _ sonS) = sonS

termGetName :: XTerm -> Int
termGetName (XTerm name _) = name

-- XOrdSubs = shared ordered Subs
-- Note: For variables and functions a unique number space is used. The
-- indexes 0..nVar-1  refert to the variables with the corresponding number
-- and the indexes nVar..nVar+nFunc-1 to terms
data IOrdSubs = IOrdSubs {
  nVar :: Int,
  -- nVar entries. Index is Varidx, maps to varNo or funcno
  ss_varMap :: [({-varNo-}Int, {-var & termNo-} Int)],
  -- nTerm entries:
  ss_termMap :: VB.Vector XTerm
 } deriving (Eq, Show)

iunify :: Int -> Int -> IExpr -> IExpr -> Either String IOrdSubs
iunify nVar nTerm exprA exprB = undefined



