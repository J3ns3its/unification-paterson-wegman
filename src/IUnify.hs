{-# LANGUAGE DeriveGeneric #-} -- required for instance NFData RExpr
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
module IUnify (
  IExpr(..),
  IXNonOrdSubs,
  IOrdSubs,
  iunify,
  checkResult,
  makeDot,
  makeTermMap,
  postProcess,
  toIExpr,
  cross
  ) where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import Data.Foldable(and)
import Data.Tuple.Extra(both)
-- import Data.Maybe
-- import Data.Either.Combinators
-- import Debug.Trace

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


-- Richard Bird:
cross :: (a -> c, b -> d) -> (a, b) -> (c, d)
cross (f, g) (x, y) = (f x, g y)

-- ****************************************************************************
-- in andere Datei verschieben
{- 
instance Show IExpr where
  show (IVar no) = ('x':) $ show no
  show (IFunc no sonS) = name : (aux sonS)
    where
      name :: Char
      name = (toEnum . negate $ no) 
      aux :: [IExpr] -> String
      aux (expr:exprS1@(_:_)) = show expr ++ ", " ++ aux exprS1
      aux [expr] = show expr
      aux [] = ""
-}      

-- ****************************************************************************
-- Types
-- ****************************************************************************

-- Var Int must be in the Range of 0 to n, Func Int is positive Int
data IExpr = IVar !Int
           | IFunc !Int [IExpr]
           deriving (Eq, Show)

-- for use in TermMap
data XTerm = XTerm {termGetName :: Int,
                    termGetSonS :: [Int]}
  deriving (Eq, Show, Generic)
instance NFData XTerm

type TermMap = VB.Vector XTerm

-- Parents Map conains List of Parent Dagindices for each Var and Fun

-- Eqivalence class
type VarMap = V.Vector Int

-- 0 to nVar -1 Entries either Cotain IXVar or IXRef
-- Ref of IExpr refers to Vector index of A IXFunc starting at nVar
-- IXFunc Paramters are either IXVar or IXRef, never IXFunc
type IXNonOrdSubs = VB.Vector IXExpr

data IXExpr = IXVar Int -- IExpr Value
            | IXRef Int -- IXNonOrdSubs reference Value
            | IXFunc Int [IXExpr] -- IFunc Value
  deriving (Eq, Show, Generic)                                          
instance NFData IXExpr

-- ordered Substitution
-- only reduce can add to this type
type OrdSub = [(Int, Int)]

-- Note: For variables and functions a unique number space is used. The
-- indexes 0..nVar-1  refert to the variables with the corresponding number
-- and the indexes nVar..nVar+nFunc-1 to terms
data IOrdSubs = IOrdSubs {
  ss_nVar :: Int,
  -- nVar entries. Index is Varidx, maps to varNo or funcNo
  ss_varMap :: [({-varNo-}Int, {-var & termNo-} Int)],
  ss_eqCls :: VarMap,
  -- nTerm entries:
  ss_termMap :: VB.Vector XTerm
 } deriving (Eq, Show, Generic)
instance NFData IOrdSubs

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
iunify :: Int -> (IExpr,IExpr) -> Either String IOrdSubs
iunify nVar task = 
  let (lft, rgt, termMap) = makeTermMap nVar task
      lenTM = nVar + (VB.length termMap)
      pNodes = getParentMap termMap nVar
      --idxTermMap :: Int -> XTerm
      idxTermMap = (\y -> (VB.!) termMap $ y - nVar)
  in case pureTry (ST.runST $ do
    -- Initiate Data Mutable Vectors
    -- Initalisation with Int instead of Nothing, so unboxed vector can be used                      
      varMap  <- VM.replicate (lenTM) (-1) 
      finMap  <- VM.replicate (lenTM) False 
      linkMap <- VBM.replicate (lenTM) []
      -- lft, rgt are the roots of the two expr trees
      setLink linkMap (lft, rgt) -- Creates undirected edge between two roots
      -- call finish first for Func Nodes
      ordSub <- foldM (finish (varMap, finMap, linkMap) nVar idxTermMap (termMap, pNodes))
                [] [(lenTM-1),(lenTM-2)..0] 
      varMapF <- V.unsafeFreeze $ VM.take nVar varMap
      return (ordSub, varMapF)
      ) of
    Left e -> case fromException e of
      Just (UnifyException text) -> Left text
      _ -> throw e
    Right (ordSub,varMapF) -> Right (IOrdSubs nVar ordSub varMapF termMap)



-- ****************************************************************************  
-- Note: finMap is iniatialised with False
-- Central function of PW algo
-- computes Equivalnece Class of a Representative
-- Initialising, create stack, do fathers, do sons,
finish :: forall s . (VM.MVector s Int -- varMap
                     , VM.MVector s Bool  -- finMap
                     , VBM.MVector s [Int]) -- linkMap
       -> Int -- nVar
       -> (Int -> XTerm) -- idxTermMap       
       -> (TermMap, VB.Vector [Int]) 
       -> OrdSub 
       -> Int -- representative
       -> ST s (OrdSub)
finish data0@(varMap0, finMap0, _) nVar idxTermMap
       dag@(_, parMap) ordSub0 r = do
  rFinished <- (VM.unsafeRead) finMap0 r
  if rFinished -- already processed
  then (return ordSub0)
  else do -- r must be set Finished here
      (setEqClsAndCheck varMap0 r r)
      >> (procStack data0 [r] $ ordSub0) 
      <* (VM.write finMap0 r True)
      >>= return 
  where
       
    procStack :: forall s . (VM.MVector s Int, VM.MVector s Bool,
                 VBM.MVector s [Int]) -> [Int] -> OrdSub -> ST s OrdSub
    procStack _ [] ordSub1 = return $ ordSub1
    procStack data1@(varMap1, finMap1, linkMap1) (s:stackS) ordSub1 =
      --homogenousCheck, error if curNode and fst are Func with different Symbol
      if s >= nVar && -- if s is Fun, a must be Fun
      ((termGetName . idxTermMap $ s)  /=
      (termGetName .  idxTermMap $ r))
      then throwNoUnifierException r $ "Unifiable: homogenous check failed:"
           ++ show s ++ " in equivalence class  "++ show r ++ "."
      else do
      -- Apply finish to fathers of s.
      ordSub2 <- foldM (finish data1 nVar idxTermMap dag) ordSub1 $ (VB.!) parMap s
      -- Process equivalence relation.
      stackOut <- foldM (procLinkAux varMap1) stackS =<< VBM.read linkMap1 s
      -- Termreduction/variable elimination for s and r
      -- if s is a function, r must be a function
      case (s == r, s >= nVar) of
      -- r musn't be set Finished here 
        (True, _) -> do procStack data1 stackOut ordSub2
        -- s is fun -> create equi relation in coresponding sons of s and r
        (False, True) -> do
          let sonPairS = uncurry zip . both (termGetSonS . idxTermMap) $ (s,r)
          mapM_ (setLink linkMap1) sonPairS
          VM.write finMap1 s True 
          procStack data1 stackOut ordSub2
            where -- todo add zip'
              zip' :: [Int] -> [Int] -> [(Int,Int)]
              zip' (a:as) (b:bs) = (a,b): zip' as bs
              zip' [] [] = []
              zip' _ _ = throwNoUnifierException r $
                        "different number of parameters for the same " ++
                        "function symbol for function r " ++ show r ++ "."
          -- s is var; add s to ordSub
        (False, False) -> do
          VM.write finMap1 s True  
          procStack data1 stackOut ((s,r):ordSub2)
         -- Process s and call procStack for new stack content. -}
     -- process link of s, add r to eqCls and linked Node to Stack 
    procLinkAux :: forall s . VM.MVector s Int -> [Int] -> Int -> ST s [Int]
    procLinkAux varMap2 stackS link = do
      linkFin <- (VM.read) varMap2 link
      if r == linkFin
      then return stackS -- no update
      else do
        setEqClsAndCheck varMap2 link r
        return $ ((link:stackS))


getParentMap :: TermMap -> Int -> VB.Vector [Int]
getParentMap termMap nVar = ST.runST $ do
  pNodesM <- VBM.replicate (nVar + VB.length termMap) []
  VB.imapM_ (aux pNodesM) termMap
  pNodesF <- VB.unsafeFreeze pNodesM
  return pNodesF
  where
    -- aux :: forall s . VBM.MVector s [Int] -> Int -> XExpr -> ST.ST s ()
    aux pNodes idx (XTerm _ childS) =
      mapM_ (VBM.modify pNodes (idx+nVar:)) childS --todo idx+nvar Kritisch?


-- ****************************************************************************
-- finish auxilary Functions

-- Error if EquCls is not Null
-- updates OrdSub if new Equivalence Class is set
setEqClsAndCheck :: forall s . VM.MVector s Int -> Int -> Int -> ST s ()
setEqClsAndCheck varMap idx eqClsIn = do
  idxEq <- (VM.read) varMap idx
  CC.when (idxEq >= 0) $
    throwNoUnifierException idx "setEqClsAndCheck: no unificator: Pointer is not Null"
  -- new eqCls is added for node
  VM.write varMap idx eqClsIn
  return $ ()

-- set equivalence relation between two nodes k1 k2
setLink :: forall s .  VBM.MVector s [Int] -> (Int, Int) -> ST s ()
setLink linkMap (k1, k2) = do {aux k1 k2; aux k2 k1; return ()}
  where
    aux k1' k2' = VBM.modify linkMap (k2':) k1'-- adds edge in node 1 to node 2


-- ****************************************************************************
-- Returns indices of root nodes and termMap.
makeTermMap :: Int -> (IExpr, IExpr) -> (Int, Int, TermMap)
makeTermMap  nVar (exprA, exprB) = ST.runST $ do
  stTermNr <- newSTRef 0
  let nTerm = (cntFunc exprB) + (cntFunc exprA)
  termMap <- VBM.replicate (nTerm) (XTerm (-1) [])
  _ <- aux termMap stTermNr exprA
  rootIdxA <- readSTRef stTermNr 
  _ <- aux termMap stTermNr exprB
  rootIdxB <- readSTRef stTermNr 
  termMapF <- VB.unsafeFreeze termMap
  return $ (rootIdxA+nVar-1, rootIdxB+nVar-1, termMapF)
  where
    -- Number of Func Knots in IExpr
    cntFunc :: IExpr -> Int
    cntFunc (IVar _) = 0
    cntFunc (IFunc _ sonS) = (1+) . sum . map cntFunc $ sonS
    -- Adds elements of IExpr recursivly to termMap.
    -- Assigns reference numbers for Termmap to single IExpr
    -- and returns the number assigned to the IExpr.
    -- The Return Int is used to add a reference to the sons of a Function in
    -- the termMap.
    aux ::
      forall s . VBM.MVector s XTerm -> STRef s Int -> IExpr -> ST s Int
    aux _ _ (IVar varNum) = return varNum
    aux termMap stTermNr (IFunc funNum sonS) = do
      -- call aux on parameters to get all son indices
      sonNum <- mapM (aux termMap stTermNr)  sonS
      thisNum <- readSTRef stTermNr
      writeSTRef stTermNr (thisNum+1)        
      VBM.write termMap thisNum (XTerm funNum sonNum)
      return (thisNum+nVar)      


-- ****************************************************************************
-- todo beschreibung PostProc
toIExpr :: IOrdSubs -> [(IExpr, IExpr)]
toIExpr iOrdSubs = map (cross (IVar, aux)) varMap
  where
    nVar = ss_nVar iOrdSubs
    termMap = ss_termMap iOrdSubs
    varMap = ss_varMap iOrdSubs
    idxTermMap :: Int -> XTerm
    idxTermMap idx = (VB.!) termMap $ idx - nVar
    aux :: Int -> IExpr
    aux termIdx =
      case (termIdx < nVar,idxTermMap termIdx) of
        (True,_) -> (IVar termIdx)
        (False, (XTerm name sonS)) -> IFunc name $ map aux sonS
{-
sharedToIExpr :: IXNonOrdSubs -> [(IExpr, IExpr)]
sharedToIExpr xSubs = zip (map IVar [0..]) . map aux . VB.toList . VB.take nVar $ xSubs
  where
    aux :: IXExpr -> IExpr
    aux (IXVar varNum) = IVar varNum
    aux (IXRef refNum) = aux . (VB.!) xSubs $ refNum
    aux (IXFunc funNum sonS) = IFunc funNum $ map aux sonS
-}
postProcess :: IOrdSubs -> IXNonOrdSubs
postProcess ordSubs = ST.runST $ do
  refMap <- VBM.replicate (nVar + VB.length termMap) (IXRef (-1))--initialising
  V.imapM_ (addRef refMap) varMap
  refMapF <- VB.unsafeFreeze refMap
  return refMapF
  where
    nVar = ss_nVar ordSubs
    termMap = ss_termMap ordSubs
    varMap = ss_eqCls ordSubs
    idxTermMap :: Int -> XTerm
    idxTermMap idx = (VB.!) termMap $ idx - nVar
    -- adds node to RefMap, recursive Calls for Nodes in Substitution
    addRef :: forall s . VBM.MVector s IXExpr -> Int -> Int -> ST s ()
    addRef refMapIn idx eqCls = do
      CC.when (eqCls < 0) (throwNoUnifierException idx "no eq Class")
      -- check if alredy in RefMap
      isInit <- VBM.read refMapIn idx 
      CC.when (isInit /= IXRef (-1)) (return ())
      case (eqCls < nVar, eqCls == idx) of 
        -- Adds reference from Var to Func, then calls addref for Func.                  
        (False, _) -> do VBM.write refMapIn idx (IXRef eqCls)
                         addRefAux refMapIn eqCls
                         return ()
        -- Var is substituted by itself                 
        (True,True) -> do VBM.write refMapIn idx (IXVar idx)
                          return ()
        -- var is substituted by another var
        -- computes Value of other var before adding reference to that Value 
        (True,False) -> do addRefAux refMapIn eqCls 
                           VBM.write refMapIn idx =<< VBM.read refMapIn eqCls
                           return ()
    addRefAux :: forall s . VBM.MVector s IXExpr -> Int -> ST s()
    addRefAux refMapIn idx = do
      if idx < nVar
      then (addRef refMapIn idx . (V.!) varMap $ idx) >> return ()
      else do
          let (XTerm name sonS) = idxTermMap idx
          -- calls addReff for sons of Fun before adding reference for Fun
          mapM_ (addRefAux refMapIn) sonS
          (\y -> VBM.write refMapIn idx (IXFunc name y))
           =<< (mapM (VBM.read refMapIn) sonS)
          return ()

   

-- ****************************************************************************
checkResult :: (Int,(IExpr,IExpr)) -> IXNonOrdSubs -> Bool
checkResult (_,task) refMap = uncurry res task
  where
    -- compare sons if function names are equal, works for IExpr and IXExpr
    -- checkSon :: (a -> a -> Bool) -> 
    checkSon fun noA sonA noB sonB | noA /= noB = False
                                   | otherwise = and $ zipWith fun sonA sonB
    res :: IExpr -> IExpr -> Bool
    res (IFunc noA sonA) (IFunc noB sonB) = checkSon res noA sonA noB sonB
    res (IVar noA) bIn = xRes ((VB.!) refMap noA) bIn
    res aIn bIn@(IVar _) = res bIn aIn
    
    xRes :: IXExpr -> IExpr -> Bool 
    xRes aIn (IVar noB) = xResX aIn $ (VB.!) refMap noB
    xRes (IXVar _) (IFunc _ _) = False
    xRes (IXFunc noA sonA) (IFunc noB sonB) = checkSon xRes noA sonA noB sonB
    xRes (IXRef noX) bIn = xRes ((VB.!) refMap noX) bIn
    
    xResX :: IXExpr -> IXExpr -> Bool
    xResX (IXVar noA) (IXVar noB) = (noA == noB)
    xResX (IXVar _) _ = False
    xResX _ (IXVar _) = False
    xResX (IXFunc noA sonA) (IXFunc noB sonB) = checkSon xResX noA sonA noB sonB    
    xResX (IXRef noA) (IXRef noB) =
      if noA == noB
      then True
      else uncurry xResX . both (refMap VB.!) $ (noA,noB)
    xResX (IXRef noA) bIn = xResX ((VB.!) refMap noA) bIn
    xResX aIn (IXRef noB) = xResX aIn $ (VB.!) refMap noB     


-- ****************************************************************************
-- Utilities
-- ****************************************************************************
-- Dot generating for DAG
-- genereates dot file contents to display dag
makeDot :: Int -> (Int, Int, TermMap) -> String
makeDot nVar (_, _, termMap)  =
  strHead ++ (concat.VB.toList.VB.imap (makeDotNode) .
              (VB.++) (VB.replicate nVar (XTerm 0 [])) $ termMap) ++ "}"
  where
    strHead = "digraph G {\n// if the value of the attribute \"ordering\" is \"in\", then the inedges of a\n// node must appear left-to-right in the same order in which they are defined\n// in the input.\n node [ordering= \"out\"]\n node [shape=none, height=0.25, fixedsize=\"true\"]\n"
    makeDotNode :: Int -> XTerm -> String
    makeDotNode idx (XTerm name sonS) =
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
