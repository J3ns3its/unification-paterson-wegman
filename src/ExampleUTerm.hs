{-# LANGUAGE MultiParamTypeClasses,  DeriveFoldable, DeriveGeneric #-}
{-# LANGUAGE TypeSynonymInstances, FlexibleInstances #-} -- enable String as argument to instance Unifiable.. String.
module ExampleUTerm (
  sUnify
)where

import GHC.Generics (Generic1) -- to make instance Foldable.. for MyFun
import Data.Tuple.Extra(second, both)
import Data.Either.Combinators

import UTerm
import TestCases


-- ****************************************************************************
-- sterm implementation of UTerm
data UFun a = UFun [a]
  deriving (Foldable, Generic1)
  
instance (Show a) => Show (UFun a) where
  show (UFun ls) = show ls

instance  Unifiable UFun String String where
  getChilds (UTerm _ (UFun childS))  = childS
  getChilds (UVar _) = error "called getChilds for UVar"
  getSym (UTerm funName _) = Left funName
  getSym (UVar varName) = Right varName
  makeUTerm (funName, uTermS) = UTerm funName $ UFun uTermS

sTermToUTerm :: STerm -> UTerm UFun String String
sTermToUTerm (Fun funName sonS) = UTerm funName $ UFun $ map sTermToUTerm sonS
sTermToUTerm (Var varName) = UVar varName

uTermToSTerm :: (UTerm UFun String String) -> STerm
uTermToSTerm uTerm =
  case getSym uTerm of
    Right varName -> Var varName
    Left funName -> Fun funName $ map uTermToSTerm $ getChilds uTerm

sUnify :: (STerm, STerm) -> Either String [(String, STerm)]
sUnify = mapRight (map $ second uTermToSTerm) . uncurry utUnify . both sTermToUTerm    

-- ****************************************************************************

