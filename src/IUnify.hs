{-# LANGUAGE DeriveGeneric #-} -- required for instance NFData RExpr
{-# LANGUAGE RankNTypes #-}
module IUnify (
  ITerm(..),
  iunify,
  iPostProcess,
  iEquiv,  
  ixNosToIVNos,  
  iApply,
--tests
  makeDot,
  makeTermMap,  
  TermMap,
  IXNonOrdSub
--  HXOrdSub,    
--  ixOrdSubToI,
--  ixNosToINos
  ) where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import Data.Foldable(and)
import Data.Tuple.Extra(both, thd3)

import Control.Conditional                   as CC
import Control.Monad
import Control.Monad.ST                      as ST
import Control.Exception
import UnliftIO.Exception --pureTry, SomeException
import qualified Data.Vector                 as VB
import qualified Data.Vector.Mutable         as VBM
import qualified Data.Vector.Unboxed         as V
import qualified Data.Vector.Unboxed.Mutable as VM
import Data.STRef(STRef, newSTRef, readSTRef, writeSTRef)
     

-- ****************************************************************************
-- Types
-- ****************************************************************************

-- Var Int must be in the Range of 0 to n, Func Int is positive Int
data ITerm = IVar !Int
           | IFunc !Int [ITerm]
           deriving (Eq, Show, Generic)
instance NFData ITerm

type IOrdSub = [(Int, ITerm)]

type INonOrdSub = VB.Vector ITerm

type TermMap = VB.Vector HXFunc
-- exclusivly for use in TermMap
data HXFunc = HXFunc {hxFuncGetName :: Int,
                    hxFuncGetSonS :: [Int]}
  deriving (Eq, Show, Generic)
instance NFData HXFunc

-- intern ordered Subtitution 
-- only term reduction can add to this type
type BVMap = [({-varNo-}Int, {-var & termNo-} Int)]

-- 0 to nVar -1 Entries either Cotain IXVar or IXRef
-- Ref of ITerm refers to Vector index of A IXFunc starting at nVar
-- IXFunc Paramters are either IXVar (only for free variables) or IXRef, never IXFunc
data IXNonOrdSub = IXNonOrdSub Int (VB.Vector IXTerm)
  deriving (Eq, Generic)
instance NFData IXNonOrdSub

data IXTerm = IXVar Int -- ITerm Value
            | IXRef Int -- IXNonOrdSub reference Value
            | IXFunc Int [IXTerm] -- IFunc Value
  deriving (Eq, Show, Generic)                                          
instance NFData IXTerm

-- Note: For variables and functions a unique number space is used. The
-- indexes 0..nVar-1  refert to the variables with the corresponding number
-- and the indexes nVar..nVar+nFunc-1 to terms
data HXOrdSub = HXOrdSub {
  ixos_nVar :: Int,
  -- nVar entries. Index is Varidx, maps to varNo or funcNo
  ixos_bvMap :: BVMap,
  -- Eqivalence class  
  ixos_eqCls :: V.Vector Int,
  -- nTerm entries:
  ixos_termMap :: TermMap
 } deriving (Eq, Show, Generic)
instance NFData HXOrdSub

data UnifyException = UnifyException String
  deriving (Eq,Show)

instance Exception UnifyException where
  -- nothing to do

throwNoUnifierException :: Int -> String -> a
throwNoUnifierException idx str =
  throw $ UnifyException $ str ++ " in index " ++ show idx ++ "."


-- ****************************************************************************
-- Boiler plate  
-- ****************************************************************************
-- core Functions         
iunify :: Int -> ITerm -> ITerm -> Either String HXOrdSub
iunify nVar termA termB = 
  let (lft, rgt, termMap) = makeTermMap nVar termA termB
      lenTM = nVar + (VB.length termMap)
      pNodes = getParentMap termMap nVar
      idxTermMap :: Int -> HXFunc
      idxTermMap = (\y -> (VB.!) termMap $ y - nVar)
  in case pureTry (ST.runST $ do
    -- Initiate Data Mutable Vectors
    -- Initalisation with Int instead of Nothing, so unboxed vector can be used                     
      eqCls  <- VM.replicate (lenTM) (-1) 
      finMap  <- VM.replicate (lenTM) False 
      linkMap <- VBM.replicate (lenTM) []
      -- lft, rgt are the roots of the two term trees
      setLink linkMap (lft, rgt) -- Creates undirected edge between two roots
      -- call finish first for Func Nodes
      ordSub <- foldM (finish (eqCls, finMap, linkMap)
                       nVar idxTermMap pNodes)
                [] [(lenTM-1),(lenTM-2)..0] 
      eqClsF <- V.unsafeFreeze  eqCls
      return (reverse ordSub, eqClsF)
      ) of
    Left e -> case fromException e of
      Just (UnifyException text) -> Left text
      _ -> throw e
    Right (ordSub,eqClsF) -> Right (HXOrdSub nVar ordSub eqClsF termMap)



-- ****************************************************************************  
-- Note: finMap is iniatialised with False
-- Central function of PW algo
-- computes Equivalnece Class of a Representative
-- Initialising, create stack, do fathers, do sons,
finish :: forall s . (VM.MVector s Int -- eqCls
                       , VM.MVector s Bool  -- finMap
                       , VBM.MVector s [Int]) -- linkMap
       -> Int -- nVar
       -> (Int -> HXFunc) -- idxTermMap       
       -> VB.Vector [Int] -- parMap
       -> BVMap 
       -> Int -- representative
       -> ST s (BVMap)
finish data0@(eqCls0, finMap0, _) nVar idxTermMap
       parMap ordSub0 r = do 
  rFinished <- (VM.unsafeRead) finMap0 r
  if rFinished -- already processed
  then (return ordSub0)
  else do -- r must be set Finished here
      (setEqClsAndCheck eqCls0 r r)
      >> (procStack data0 [r] $ ordSub0) 
      <* (VM.write finMap0 r True)
      >>= return 
  where
       
    procStack :: forall s . (VM.MVector s Int, VM.MVector s Bool,
                 VBM.MVector s [Int]) -> [Int] -> BVMap -> ST s BVMap
    procStack _ [] ordSub1 = return $ ordSub1
    procStack data1@(eqCls1, finMap1, linkMap1) (s:stackS) ordSub1 =
      --homogenousCheck, error if curNode and fst have different Func Symbol
      if s >= nVar && -- if s is Fun, r must be Fun
        ((hxFuncGetName . idxTermMap $ s)  /=
        (hxFuncGetName .  idxTermMap $ r))
      then throwNoUnifierException r $ "Unifiable: homogenous check failed:"
           ++ show s ++ " in equivalence class  "++ show r ++ "."
      else do
        -- Apply finish to fathers of s.
        ordSub2 <-
          foldM (finish data1 nVar idxTermMap parMap) ordSub1 $ (VB.!) parMap s
        -- Process equivalence relation.
        stackOut <- foldM (procLink eqCls1) stackS =<< VBM.read linkMap1 s
        -- Termreduction/variable elimination for s and r
        -- if s is a function, r must be a function
        if s == r
        -- r musn't be set Finished here
        then procStack data1 stackOut ordSub2
        -- s is fun -> create equi relation in coresponding sons of s and r
        else if s >= nVar then do
          let sonPairS = uncurry zip . both (hxFuncGetSonS . idxTermMap) $ (s,r)
          mapM_ (setLink linkMap1) sonPairS
          VM.write finMap1 s True 
          procStack data1 stackOut ordSub2
          -- s is var; add s to ordSub
        else do
          VM.write finMap1 s True  
          procStack data1 stackOut ((s,r):ordSub2)
    -- Process s and call procStack for new stack content.
    -- process link of s, add r to eqCls and linked Node to Stack 
    procLink :: forall s . VM.MVector s Int -> [Int] -> Int -> ST s [Int]
    procLink eqCls2 stackS link = do -- todo eqCls 2 umbenennen
      linkFin <- (VM.read) eqCls2 link
      if r == linkFin
      then return stackS -- no update
      else do
        setEqClsAndCheck eqCls2 link r
        return $ ((link:stackS))

-- parentMap contains indices for parent nodes in dag
getParentMap :: TermMap -> Int -> VB.Vector [Int]
getParentMap termMap nVar = ST.runST $ do
  pMapM <- VBM.replicate (nVar + VB.length termMap) []
  VB.imapM_ (aux pMapM) termMap
  VB.unsafeFreeze pMapM  
  where
    -- aux :: forall s . VBM.MVector s [Int] -> Int -> XTerm -> ST.ST s ()
    aux pNodes idx (HXFunc _ sonS) =
      mapM_ (VBM.modify pNodes (idx+nVar:)) sonS


-- ****************************************************************************
-- finish auxilary Functions

-- Error if eqCls is not Null
-- updates eqCls if new Class is set
setEqClsAndCheck :: forall s . VM.MVector s Int -> Int -> Int -> ST s ()
setEqClsAndCheck eqCls idx eqClsIn = do
  idxEq <- (VM.read) eqCls idx
  CC.when (idxEq >= 0) $
    throwNoUnifierException idx
      "setEqClsAndCheck: no unificator: Pointer is not Null"
  -- new eqCls is added for node
  VM.write eqCls idx eqClsIn
  return $ ()

-- set equivalence relation between two nodes k1 k2
setLink :: forall s .  VBM.MVector s [Int] -> (Int, Int) -> ST s () 
setLink linkMap (k1, k2) = do {aux k1 k2; aux k2 k1; return ()} -- todo no self reference 
  where
    aux k1' k2' = VBM.modify linkMap (k2':) k1'-- adds edge in node 1 to node 2


-- ****************************************************************************
-- Returns indices of root nodes and termMap.
-- termTap Represent DAG-Function nodes with Func Number and Son indices.
makeTermMap :: Int -> ITerm -> ITerm -> (Int, Int, TermMap)
makeTermMap  nVar termA termB = ST.runST $ do
  stTermNr <- newSTRef 0
  let nTerm = (cntFunc termB) + (cntFunc termA)
  termMap <- VBM.new nTerm
  rootIdxA <- getIdx termMap stTermNr termA
  rootIdxB <- getIdx termMap stTermNr termB
  termMapF <- VB.unsafeFreeze termMap
  return $ (rootIdxA, rootIdxB, termMapF)
  where
    -- Number of Func Nodes in ITerm
    cntFunc :: ITerm -> Int
    cntFunc (IVar _) = 0
    cntFunc (IFunc _ sonS) = (1+) . sum . map cntFunc $ sonS
    -- Adds elements of ITerm recursivly to termMap.
    -- Assigns reference numbers for Termmap to single ITerm
    -- and returns the number assigned to the ITerm.
    getIdx ::
      forall s . VBM.MVector s HXFunc -> STRef s Int -> ITerm -> ST s Int
    getIdx _ _ (IVar varNum) = return varNum
    getIdx termMap stTermNr (IFunc funNum sonS) = do
      -- call getIdx on parameters to get all son indices
      sonNum <- mapM (getIdx termMap stTermNr)  sonS
      thisNum <- readSTRef stTermNr
      writeSTRef stTermNr (thisNum+1)        
      VBM.write termMap thisNum (HXFunc funNum sonNum)
      return (thisNum+nVar)      


-- ****************************************************************************

ixNosToIVNos :: IXNonOrdSub -> INonOrdSub
ixNosToIVNos (IXNonOrdSub nVar ixNos) = ST.runST $ do
  nosM <- VBM.new $ VB.length ixNos
  -- iterates first over IXFunc entries of the ixNos Vector:
  mapM_ (aux nosM) [nVar..(VB.length ixNos)-1]
  mapM_ (aux nosM) [0..nVar]
  VB.unsafeFreeze $ VBM.take nVar nosM
  where
    aux :: forall s . VBM.MVector s ITerm -> Int -> ST s ()
    aux nosM idx = case ixNos VB.! idx of
      (IXVar nv)   -> store (IVar nv) -- free variable
      (IXRef nref) -> CC.when (nref /= -1) $ getRef nref >>= store -- bound variable
      (IXFunc s childs) -> -- childs: IXVar (free variable) or IXRef
        mapM (\c -> case c of { IXVar nv -> return $ IVar nv;
                                IXRef nref -> getRef nref}) childs >>= store . (IFunc s)
      where
        store iterm = VBM.unsafeWrite nosM idx iterm
        getRef nref = VBM.unsafeRead nosM nref
      
iApply :: VB.Vector ITerm -> ITerm -> ITerm
iApply subV (IVar varNum) = (VB.!) subV varNum
iApply subV (IFunc funNum sonS) = IFunc funNum $ map (iApply subV) sonS

-- called for result of iUnify
iPostProcess :: HXOrdSub -> IXNonOrdSub
iPostProcess (HXOrdSub nVar _ eqCls termMap) = ST.runST $ do
  refMap <- VBM.replicate (nVar + VB.length termMap) (IXRef (-1)) --init
  mapM_ (addRefVar refMap) [0..nVar-1]
  VB.unsafeFreeze refMap >>= return . IXNonOrdSub nVar 
  where
    idxTermMap :: Int -> HXFunc
    idxTermMap idx = (VB.!) termMap $ idx - nVar
    -- adds node to RefMap, recursive Calls for Nodes in Subtitution
    addRefVar :: forall s . VBM.MVector s IXTerm -> Int -> ST s ()
    addRefVar refMapIn idx = do
      -- check if alredy in RefMap
      CC.whenM (VBM.read refMapIn idx >>= return . (== IXRef (-1))) $
        if rep >= nVar
        -- Adds reference from Var to Func, then calls addref for Func.                  
        then do VBM.write refMapIn idx (IXRef rep)
                addRefFunc refMapIn rep
        -- Var is subtituted by itself or another free Var                
        else VBM.write refMapIn idx (IXVar rep)
      where rep = (V.!) eqCls idx
    addRefFunc :: forall s . VBM.MVector s IXTerm -> Int -> ST s()
    addRefFunc refMapIn idx = do
      if idx < nVar
      then (addRefVar refMapIn idx)
      else do
        CC.whenM (VBM.read refMapIn idx >>= return . (== IXRef (-1))) $ do
          let (HXFunc name sonS) = idxTermMap idx
          -- calls addRefFunc for sons of Fun before adding reference for Fun
          mapM_ (addRefFunc refMapIn) sonS
          mapM (aux) sonS >>= (\y -> VBM.write refMapIn idx (IXFunc name y))
      where
        aux sonNum =
          if sonNum < nVar
          then VBM.read refMapIn sonNum
          else return (IXRef sonNum)

-- ****************************************************************************
iEquiv :: IXNonOrdSub -> ITerm -> ITerm -> Bool
iEquiv (IXNonOrdSub _ refMap) termA termB = comp termA termB
  where
    -- compare sons if function numbers are equal, works for ITerm and IXTerm
    -- checkSon :: (a -> a -> Bool) -> 
    checkSon fun noA sonA noB sonB =
      (noA == noB) && (and $ zipWith fun sonA sonB)
    comp :: ITerm -> ITerm -> Bool
    comp (IFunc noA sonA) (IFunc noB sonB) = checkSon comp noA sonA noB sonB
    comp (IVar noA) bIn = xComp ((VB.!) refMap noA) bIn
    comp aIn bIn@(IVar _) = comp bIn aIn
    
    xComp :: IXTerm -> ITerm -> Bool 
    xComp aIn (IVar noB) = xCompX aIn $ (VB.!) refMap noB
    xComp (IXVar _) (IFunc _ _) = False
    xComp (IXFunc noA sonA) (IFunc noB sonB) = checkSon xComp noA sonA noB sonB
    xComp (IXRef noX) bIn = xComp ((VB.!) refMap noX) bIn
    
    xCompX :: IXTerm -> IXTerm -> Bool
    xCompX (IXVar noA) (IXVar noB) = (noA == noB)
    xCompX (IXVar _) _ = False
    xCompX _ (IXVar _) = False
    xCompX (IXFunc noA sonA) (IXFunc noB sonB) = checkSon xCompX noA sonA noB sonB    
    xCompX (IXRef noA) (IXRef noB) =
      if noA == noB
      then True
      else uncurry xCompX . both (refMap VB.!) $ (noA,noB)
    xCompX (IXRef noA) bIn = xCompX ((VB.!) refMap noA) bIn
    xCompX aIn (IXRef noB) = xCompX aIn $ (VB.!) refMap noB     


-- ****************************************************************************
-- Utilities
-- ****************************************************************************
-- Generating Graphviz Dot File contents to display DAG.
makeDot :: Int -> ITerm -> ITerm -> String
makeDot nVar termA termB  =
  strHead ++ (concat.VB.toList.VB.imap (makeDotNode) .
              (VB.++) (VB.replicate nVar (HXFunc 0 [])) .
              thd3 . makeTermMap nVar termA $ termB) ++ "}"
  where
    strHead = "digraph G {\n"
    makeDotNode :: Int -> HXFunc -> String
    makeDotNode idx (HXFunc name sonS) =
      if idx < nVar
      then num ++ " [label=\"" ++ num ++ ":" ++ show idx ++ "\"]\n\n"
      else num ++ " [label=\"" ++ num ++ ":" ++ show (toEnum' . ((-1) *) $ name) ++
           "\"]\n"  ++ (concat $ zipWith aux [0..] sonS) ++ "\n"
      where
        toEnum' :: Int -> Char
        toEnum' = toEnum
        num = show idx
        aux :: Int -> Int -> String
        aux sonIdx sonNum = num ++ " -> " ++ show sonNum ++
          "[label=\"" ++ show sonIdx ++ "\"]\n"


instance Show IXNonOrdSub where
  show (IXNonOrdSub _ vec) = concatMap (\y -> show y ++ "\n") $ VB.toList vec


  
