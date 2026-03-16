{-# LANGUAGE DeriveGeneric #-} -- required for instance NFData RExpr
{-# LANGUAGE RankNTypes #-}
module IUnify (
  ITerm(..),
  iUnify,
  iPostProcess,
  iEquiv,  
  ixNosToINos,
  ixOsToIOs,
  iApply,
--tests todo rauswerfen
  makeDot,
  makeTermMap,  
  TermMap,
  IXNos
--  IURes
  ) where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import Data.Foldable(and)
import Data.Tuple.Extra(second, both, thd3)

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

-- |Algorithm will be more efficient if IVar symbols are consecutive
-- numbers starting from zero.
data ITerm = IVar !Int -- ^ Int must be in the range of 0 to nV -1.
           | IFunc !Int [ITerm] -- ^ Int represents the symbol name.
           deriving (Eq, Show, Generic)
instance NFData ITerm

-- |ITerm ordered substitution
type IOs = [(Int, ITerm)]

-- |ITerm non-ordered substitution.
type INos = VB.Vector ITerm

type TermMap = VB.Vector TMFunc
-- exclusivly for use in TermMap
data TMFunc = TMFunc {tmfuncGetName :: Int,
                    tmfuncGetSonS :: [Int]}
  deriving (Eq, Show, Generic)
instance NFData TMFunc

-- intern ordered Subtitution 
-- only term reduction can add to this type
type IXOs = [({-varNo-}Int, {-var & termNo-} Int)]

-- 0 to nV -1 Entries either Cotain IXVar or IXRef
-- Ref of ITerm refers to Vector index of A IXFunc starting at nV
-- IXFunc Paramters are either IXVar (only for free var) or IXRef, never IXFunc
data IXNos = IXNos Int (VB.Vector IXTerm)
  deriving (Eq, Generic)
instance NFData IXNos

instance Show IXNos where
  show (IXNos _ vec) = concatMap (\y -> show y ++ "\n") $ VB.toList vec

data IXTerm = IXVar Int -- ITerm Value
            | IXRef Int -- IXNos reference Value
            | IXFunc Int [IXTerm] -- IFunc Value
  deriving (Eq, Show, Generic)                                          
instance NFData IXTerm

-- Note: For variables and functions a unique number space is used. The
-- indexes 0..nV-1  refert to the variables with the corresponding number
-- and the indexes nV..nV+nFunc-1 to terms
data IURes = IURes {
  iures_nV :: Int,
  -- nV entries. Index is Varidx, maps to varNo or funcNo
  iures_ixOs :: IXOs,
  -- Eqivalence class  
  iures_eqCls :: V.Vector Int,
  -- nTerm entries:
  iures_termMap :: TermMap
 } deriving (Eq, Show, Generic)
instance NFData IURes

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
-- |Computes MGU for two ITerms. First parameter nV is the highest variable
-- symbol number plus one.
iUnify :: Int -> ITerm -> ITerm -> Either String IURes
iUnify nV termA termB = 
  let (lft, rgt, termMap) = makeTermMap nV termA termB
      nK = nV + (VB.length termMap)
      pNodes = getParentMap termMap nV
      getTMFunc :: Int -> TMFunc
      getTMFunc = (\y -> (VB.!) termMap $ y - nV)
  in case pureTry (ST.runST $ do
    -- Initiate Data Mutable Vectors
    -- Initalisation with Int instead of Nothing, so unboxed vector can be used                     
      eqCls  <- VM.replicate (nK) (-1) 
      finMap  <- VM.replicate (nK) False 
      linkMap <- VBM.replicate (nK) []
      -- lft, rgt are the roots of the two term trees
      setLink linkMap (lft, rgt) -- Add equivalence relation between two roots
      -- call finish first for func nodes
      ordSub <- foldM (finish (eqCls, finMap, linkMap)
                       nV getTMFunc pNodes)
                [] [(nK-1),(nK-2)..0] 
      eqClsF <- V.unsafeFreeze  eqCls
      return (reverse ordSub, eqClsF)
      ) of
    Left e -> case fromException e of
      Just (UnifyException text) -> Left text
      _ -> throw e
    Right (ordSub,eqClsF) -> Right (IURes nV ordSub eqClsF termMap)



-- ****************************************************************************  
-- Note: finMap is iniatialised with False
-- Central function of PW algo
-- computes Equivalnece Class of a Representative
-- Initialising, create stack, do fathers, do sons,
finish :: forall s . (VM.MVector s Int -- eqCls
                       , VM.MVector s Bool  -- finMap
                       , VBM.MVector s [Int]) -- linkMap
       -> Int -- nV
       -> (Int -> TMFunc) -- getTMFunc       
       -> VB.Vector [Int] -- parMap
       -> IXOs 
       -> Int -- representative
       -> ST s (IXOs)
finish data0@(eqCls0, finMap0, _) nV getTMFunc
       parMap ordSub0 r = do 
  rFinished <- (VM.unsafeRead) finMap0 r
  if rFinished -- already processed
  then (return ordSub0)
  else do -- r must be set Finished here after stack was processed
      (setEqClsAndCheck eqCls0 r r)
      >> (procStack data0 [r] $ ordSub0) 
      <* (VM.unsafeWrite finMap0 r True)
      >>= return 
  where
    procStack :: forall s . (VM.MVector s Int, VM.MVector s Bool,
                 VBM.MVector s [Int]) -> [Int] -> IXOs -> ST s IXOs
    procStack _ [] ordSubIn = return $ ordSubIn
    procStack data1@(eqCls1, finMap1, linkMap) (s:stackS) ordSubIn =
      --homogenousCheck, error if curNode and fst have different Func Symbol
      if s >= nV && -- Note: if s is a function, r must be a function
        ((tmfuncGetName . getTMFunc $ s)  /=
        (tmfuncGetName .  getTMFunc $ r))
      then throwNoUnifierException r $ "Unifiable: homogenous check failed:"
           ++ show s ++ " in equivalence class  "++ show r ++ "."
      else do
        -- Apply finish to fathers of s:
        ordSubOut <-
          foldM (finish data1 nV getTMFunc parMap) ordSubIn $ (VB.!) parMap s
        -- Process equivalence relation:
        stackOut <- foldM (procLink eqCls1) stackS =<< VBM.unsafeRead linkMap s
        -- Termreduction/variable elimination for s and r.
        if s == r
        -- r musn't be set Finished here
        then procStack data1 stackOut ordSubOut
        -- s is fun -> create equi relation in coresponding sons of s and r
        else do
          VM.unsafeWrite finMap1 s True 
          if s >= nV then do
            let sonPairS =
                  uncurry zip . both (tmfuncGetSonS . getTMFunc) $ (s,r)
            mapM_ (setLink linkMap) sonPairS
            procStack data1 stackOut ordSubOut
            -- s is var; add s to ordSub
          else do
           -- mark s as finished and call procStack for new stack content.
            procStack data1 stackOut ((s,r):ordSubOut)
    -- process t, which is a link of s, adds t to stack if not already in class
    procLink :: forall s . VM.MVector s Int -> [Int] -> Int -> ST s [Int]
    procLink eqCls1 stackS t = do
      tRep <- (VM.unsafeRead) eqCls1 t
      if r == tRep
      then return stackS -- no update
      else do
        setEqClsAndCheck eqCls1 t r
        return $ ((t:stackS))

-- parentMap contains indices for parent nodes in dag
getParentMap :: TermMap -> Int -> VB.Vector [Int]
getParentMap termMap nV = ST.runST $ do
  pMapM <- VBM.replicate (nV + VB.length termMap) []
  VB.imapM_ (aux pMapM) termMap
  VB.unsafeFreeze pMapM  
  where
    -- aux :: forall s . VBM.MVector s [Int] -> Int -> XTerm -> ST.ST s ()
    aux pNodes idx (TMFunc _ sonS) =
      mapM_ (VBM.unsafeModify pNodes (idx+nV:)) sonS


-- ****************************************************************************
-- finish auxilary Functions

-- Error if eqCls is not Null
-- updates eqCls if new Class is set
setEqClsAndCheck :: forall s . VM.MVector s Int -> Int -> Int -> ST s ()
setEqClsAndCheck eqCls idx eqClsIn = do
  idxEq <- (VM.unsafeRead) eqCls idx
  CC.when (idxEq >= 0) $
    throwNoUnifierException idx
      "setEqClsAndCheck: no unificator: Pointer is not Null"
  -- new eqCls is added for node
  VM.unsafeWrite eqCls idx eqClsIn
  return $ ()

-- set equivalence relation between two nodes k1 k2
setLink :: forall s .  VBM.MVector s [Int] -> (Int, Int) -> ST s () 
setLink linkMap (k1, k2) | k1 == k2 = return ()
                         | otherwise = do {aux k1 k2; aux k2 k1; return ()}
  where
    aux k1' k2' = VBM.modify linkMap (k2':) k1'-- adds edge in node 1 to node 2


-- ****************************************************************************
-- Returns indices of root nodes and termMap.
-- termTap Represent DAG-Function nodes with Func Number and Son indices.
makeTermMap :: Int -> ITerm -> ITerm -> (Int, Int, TermMap)
makeTermMap  nV termA termB = ST.runST $ do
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
      forall s . VBM.MVector s TMFunc -> STRef s Int -> ITerm -> ST s Int
    getIdx _ _ (IVar varNum) | 0 <= varNum && varNum < nV = return varNum
                             | otherwise = error "varnum out of range"
    getIdx termMap stTermNr (IFunc funNum sonS) = do
      -- call getIdx on parameters to get all son indices
      sonNum <- mapM (getIdx termMap stTermNr)  sonS
      thisNum <- readSTRef stTermNr
      writeSTRef stTermNr (thisNum+1) 
      VBM.unsafeWrite termMap thisNum (TMFunc funNum sonNum)
      return (thisNum+nV)      


-- ****************************************************************************
-- |Gets ordered substitution from result of iUnify.
ixOsToIOs :: IURes -> IOs
ixOsToIOs (IURes nVar ixNos _ termMap) = map (second aux) ixNos
  where
    getTMFunc idx = (VB.!) termMap $ idx - nVar
    aux :: Int -> ITerm
    aux termIdx =
      case (termIdx < nVar, getTMFunc termIdx) of
        (True,_) -> (IVar termIdx)
        (False, (TMFunc name sonS)) -> IFunc name $ map aux sonS

-- |Gets ordered substitution from result of iPostProcess.        
ixNosToINos :: IXNos -> INos
ixNosToINos (IXNos nV ixNos) = ST.runST $ do
  nosM <- VBM.replicate (VB.length ixNos) unused
  -- iterates first over IXFunc entries of the ixNos Vector:
  mapM_ (auxF nosM) [nV..(VB.length ixNos)-1]
  VB.generateM nV (auxV nosM)
  where
    unused = (IVar (-1))
    -- process variable entry
    auxV :: forall s . VBM.MVector s ITerm -> Int -> ST s (ITerm)
    auxV nosM idx = case ixNos VB.! idx of
      (IXVar nv)   -> return (IVar nv)         -- free variable
      (IXRef nref) -> VBM.unsafeRead nosM nref -- bound variable
      _ -> error "assert-will never be executed"
    -- process function entry
    auxF :: forall s . VBM.MVector s ITerm -> Int -> ST s ()
    auxF nosM idx = do
      case ixNos VB.! idx of
        (IXFunc s childs) -> do -- childs: IXVar (free variable) or IXRef
          entry <- VBM.unsafeRead nosM idx
          CC.when (entry == unused) $ -- missing pattern warning can be ignored
            mapM (\c -> case c of { IXVar nv -> return $ IVar nv;
                                    IXRef nref -> getRef nref}) childs
            >>= store . (IFunc s)
        _ -> return () -- unused entry
      where
        store iterm = VBM.unsafeWrite nosM idx iterm
        getRef nref = do
          entry <- VBM.unsafeRead nosM nref
          if entry /= unused then
            return entry -- was already calculated
          else -- found forward reference (is very rare):
            auxF nosM nref >> VBM.unsafeRead nosM nref

-- |Applies non-ordered substitution to ITerm.
iApply :: INos -> ITerm -> ITerm
iApply subV (IVar varNum) = (VB.!) subV varNum
iApply subV (IFunc funNum sonS) = IFunc funNum $ map (iApply subV) sonS


-- ****************************************************************************

-- |Computes shared non-ordered substitution. Function is called for result of
-- iUnify.
iPostProcess :: IURes -> IXNos
iPostProcess (IURes nV _ eqCls termMap) = ST.runST $ do
  ixNos <- VBM.replicate (nV + VB.length termMap) (IXRef (-1)) --init
  mapM_ (addRefNode ixNos) [0..nV-1]
  VB.unsafeFreeze ixNos >>= return . IXNos nV 
  where
    getTMFunc :: Int -> TMFunc
    getTMFunc idx = (VB.!) termMap $ idx - nV
    addRefNode :: forall s . VBM.MVector s IXTerm -> Int -> ST s()
    addRefNode ixNosIn idx = do
      -- check if already in ixNos
      CC.whenM (VBM.unsafeRead ixNosIn idx >>= return . (== IXRef (-1))) $
        if idx >= nV then do
          let (TMFunc name sonS) = getTMFunc idx
          -- calls addRefNode for sons of Fun before calculating new sons list
          mapM_ (addRefNode ixNosIn) sonS
          mapM aux sonS >>= (\y -> VBM.unsafeWrite ixNosIn idx (IXFunc name y))
        else if rep >= nV then do
          -- Adds reference from Var to Func, then calls addref for Func.                  
          VBM.unsafeWrite ixNosIn idx (IXRef rep)
          addRefNode ixNosIn rep
        else
          -- Var is subtituted by itself or another free Var                          
          VBM.unsafeWrite ixNosIn idx (IXVar rep)
      where
        rep = (V.!) eqCls idx
        aux sonNum =
          if sonNum < nV
          then VBM.unsafeRead ixNosIn sonNum
          else return (IXRef sonNum)

-- ****************************************************************************
-- |Tests, if a given shared non-ordered substitution unifies two ITerms.
iEquiv :: IXNos -> ITerm -> ITerm -> Bool
iEquiv (IXNos _ ixNos) termA termB = comp termA termB
  where
    -- compare sons if function numbers are equal, works for ITerm and IXTerm
    -- checkSon :: (a -> a -> Bool) -> 
    checkSon fun noA sonA noB sonB =
      (noA == noB) && (and $ zipWith fun sonA sonB)
    comp :: ITerm -> ITerm -> Bool
    comp (IFunc noA sonA) (IFunc noB sonB) = checkSon comp noA sonA noB sonB
    comp (IVar noA) bIn = xComp ((VB.!) ixNos noA) bIn
    comp aIn bIn@(IVar _) = comp bIn aIn
    
    xComp :: IXTerm -> ITerm -> Bool 
    xComp aIn (IVar noB) = xCompX aIn $ (VB.!) ixNos noB
    xComp (IXVar _) (IFunc _ _) = False
    xComp (IXFunc noA sonA) (IFunc noB sonB) = checkSon xComp noA sonA noB sonB
    xComp (IXRef noX) bIn = xComp ((VB.!) ixNos noX) bIn
    
    xCompX :: IXTerm -> IXTerm -> Bool
    xCompX (IXVar noA) (IXVar noB) = (noA == noB)
    xCompX (IXVar _) _ = False
    xCompX _ (IXVar _) = False
    xCompX (IXFunc noA sonA) (IXFunc noB sonB) =
      checkSon xCompX noA sonA noB sonB    
    xCompX (IXRef noA) (IXRef noB) =
      if noA == noB
      then True
      else uncurry xCompX . both (ixNos VB.!) $ (noA,noB)
    xCompX (IXRef noA) bIn = xCompX ((VB.!) ixNos noA) bIn
    xCompX aIn (IXRef noB) = xCompX aIn $ (VB.!) ixNos noB     


-- ****************************************************************************
-- Utilities
-- ****************************************************************************
-- todo rauswerfen
-- Generating Graphviz Dot File contents to display DAG.
makeDot :: Int -> ITerm -> ITerm -> String
makeDot nV termA termB  =
  strHead ++ (concat.VB.toList.VB.imap (makeDotNode) .
              (VB.++) (VB.replicate nV (TMFunc 0 [])) .
              thd3 . makeTermMap nV termA $ termB) ++ "}"
  where
    strHead = "digraph G {\n"
    makeDotNode :: Int -> TMFunc -> String
    makeDotNode idx (TMFunc name sonS) =
      if idx < nV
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


  
