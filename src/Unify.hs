{-# LANGUAGE MultiParamTypeClasses, DeriveFunctor, DeriveFoldable, DeriveTraversable, DeriveGeneric #-}
{-# LANGUAGE TypeSynonymInstances, FlexibleInstances #-} -- enable String as argument to instance Unifiable.. String.
module Unify(
  SExpr(..),
  XExpr(..),
  UTerm(..),
  Unifiable(..),
  testUTErm1
)where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import qualified Data.Hashable as Hash
import GHC.Generics (Generic1) -- to make instance Foldable.. for MyFun
import Data.Foldable(toList)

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

data OrdSub t s v  = OrdSub [(v, UTerm t s v)]

data NonOrdSub t s v = NonOrdSub [(v, UTerm t s v)]

-- First Element are Subs from v to Either a Variable or a Pointer to Function
-- second Element is list of Function Idx and the Function itself
data SharedSub s v = SharedSub ([(v, XExpr s v)], [(Int, XExpr s v)])

-- References shared Substitution
data XExpr s v = XVar v | XRef Int | XFunc s [XExpr s v]
  deriving (Eq, Show)
 

data UTerm t s v 
    = UVar !v
    | UTerm !s (t (UTerm t s v))
  deriving (Functor, Foldable, Traversable, Generic1)

instance Unifiable t s v => Show (UTerm t s v) where 
  show (UVar var) = "UVar" ++ show var
  show uIn@(UTerm fun trav) = "UFun" ++ show fun ++ show (toList trav)

  
class (Foldable t,
       Eq s, Show s, -- Identifier for Function
       Eq v, Show v) -- Identifier for Variable
      => Unifiable t s v where
  getChilds :: (UTerm t s v) -> [(UTerm t s v)]
  getSym    :: (UTerm t s v) -> Either s v

unifyOrdSub :: Unifiable t s v => ((UTerm t s v),(UTerm t s v)) -> Either String (OrdSub t s v)
unifyOrdSub = undefined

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

cmpShared :: Unifiable t s v => ((UTerm t s v), (UTerm t s v)) -> SharedSub s v -> Either String Bool
cmpShared = undefined


data UFun a = UFun [a]
  deriving (Foldable, Generic1)
  
instance (Show a) => Show (UFun a) where
  show (UFun ls) = show ls
  

instance  Unifiable UFun String String where
  getChilds (UTerm _ (UFun childS))  = childS
  getChilds (UVar _) = []
  getSym (UTerm funName _) = Right funName
  getSym (UVar varName) = Left varName


testUTErm0 :: UTerm UFun String String
testUTErm0 = UTerm "F" $ UFun [(UVar "X"), (UVar "X")]

testUTErm1 :: UTerm UFun String String
testUTErm1 = UTerm "F" $ UFun [UTerm "G" $ UFun [(UVar "X"), (UVar "X")],UTerm "G" $ UFun [(UVar "X"), (UVar "X")]]

