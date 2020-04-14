{-# LANGUAGE MultiParamTypeClasses,  DeriveFoldable, DeriveGeneric #-}
{-# LANGUAGE TypeSynonymInstances, FlexibleInstances #-} -- enable String as argument to instance Unifiable.. String.
module ExampleUTerm (
  sExprToUTerm,
  uTermToSExpr
)where

import GHC.Generics (Generic1) -- to make instance Foldable.. for MyFun

import UTerm
import TestCases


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

