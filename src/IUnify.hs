{-# LANGUAGE DeriveGeneric #-} -- required for instance NFData RExpr
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
module IUnify (
  IExpr(..),
  ITask,
  RefMap,
  iunify,
  checkResult,
  makeDot,
  makeDag,
  makeRefMap
  ) where


import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import Data.List(foldl')
import Data.Foldable(and)
import Data.Tuple.Extra(both, first, second, uncurry3)
import Data.Maybe
import Data.Either.Combinators
import Debug.Trace

import Control.Conditional                   as CC
import Control.Monad
import Control.Monad.ST                      as ST
import Control.Exception
import UnliftIO.Exception --pureTry, SomeException
import qualified Data.Vector                 as VB
import qualified Data.Vector.Mutable         as VBM
import qualified Data.Vector.Unboxed         as V
import qualified Data.Vector.Unboxed.Mutable as VM
import Data.Bits
import Data.List
import Data.STRef(STRef, newSTRef, readSTRef, writeSTRef)

data IXExpr = IXVar Int | IXRef Int | IXFunc Int [IXExpr]
  deriving (Eq, Show, Generic)                                          
instance NFData IXExpr

instance Show IExpr where
  show (IVar no) = ('x':) $ show no
  show (IFunc no sonS) = name : (show sonS)
    where
      name :: Char
      name = (toEnum . negate $ no) 
      aux :: [IExpr] -> String
      aux (expr:exprS1@(_:_)) = show expr ++ ", " ++ aux exprS1
      aux [expr] = show expr
      aux [] = ""

-- (nVar, nTerm, (ExprA, ExprB))
type ITask = (Int,Int,(IExpr,IExpr))

-- Var Int must be in the Range of 0 to n, Func Int from n+1 to m
data IExpr = IVar !Int
           | IFunc !Int [IExpr]
           deriving (Eq)
 
--type IOrdSubs = (OrdVar, VarMap)

-- ****************************************************************************
-- Parents Map conains List of Parent Dagindices for each Var and Fun
type ParMap = VB.Vector [Int]

-- indices 0 to nVar-1 are not used, Variables dont have children or values
type TermMap = VB.Vector XTerm

-- for use in TermMap
data XTerm = XTerm Int [Int]
  deriving (Eq, Show, Generic)
instance NFData XTerm

termGetSon :: XTerm -> [Int]
termGetSon (XTerm _ sonS) = sonS

termGetName :: XTerm -> Int
termGetName (XTerm name _) = name

-- (nextNum, [sons])
--type MakeCtx = (Int, [Int])

-- ****************************************************************************
-- Dag

-- Returns reduced dag and number of root knot.
-- No undirected edges are added.
makeDag :: Int -> Int -> (IExpr, IExpr) -> (Int, Int, TermMap)
-- parentpointer to the rootknot is deleted in the finished dag
makeDag  nVar nTerm (exprA, exprB) = ST.runST $ do
  stTermNr <- newSTRef 0
  termMap <- VBM.replicate (nTerm) (XTerm (-1) [])
   -- rootknot is added, allows easier traversation of the two expr
  _ <- makeDagAux nVar termMap stTermNr exprA
  rootIdxA <- readSTRef stTermNr 
  _ <- makeDagAux nVar termMap stTermNr exprB
  rootIdxB <- readSTRef stTermNr 
  termMapF <- VB.unsafeFreeze termMap
  return $ (rootIdxA+nVar-1, rootIdxB+nVar-1, termMapF)
    
-- input: IExpr (next free Fun number,
-- sibling list containing knots which have the same parent as this IExpr, termMap)
-- ReturnValue:
-- (nextNum, thisKnotNumber (must be a List with one element))
makeDagAux ::
  forall s . Int -> VBM.MVector s XTerm -> STRef s Int -> IExpr -> ST s Int
makeDagAux _ _ stTermNr (IVar varNum) =
  return varNum
makeDagAux nVar termMap stTermNr (IFunc funNum sonS) = do
  -- call makeDagAux on Parameters to get all Son indices
  sonNum <- mapM (makeDagAux nVar termMap stTermNr) $ sonS
  thisNum <- readSTRef stTermNr
  VBM.write termMap thisNum (XTerm funNum sonNum)
  writeSTRef stTermNr (thisNum+1)  
  return (thisNum+nVar)


-- ****************************************************************************
-- Dot generating
-- genereates dot file contents to display dag
makeDot :: Int -> (Int, Int, TermMap) -> String
makeDot nVar (_, _, termMap)  =
  strHead ++ (concat.VB.toList.VB.imap (makeDotKnot nVar) .
              (VB.++) (VB.replicate nVar (XTerm 0 [])) $ termMap) ++ "}"
  where
    strHead = "digraph G {\n// if the value of the attribute \"ordering\" is \"in\", then the inedges of a\n// node must appear left-to-right in the same order in which they are defined\n// in the input.\n node [ordering= \"out\"]\n node [shape=none, height=0.25, fixedsize=\"true\"]\n"

makeDotKnot :: Int -> Int -> XTerm -> String
makeDotKnot nVar idx (XTerm name sonS) =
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

-- ****************************************************************************
-- Types
-- ****************************************************************************

-- Marks knot 'knot' as finished.
-- Note: setFinished is always called after setEqCls was called. Thus there
-- is no need here to check for non-existing knot entries in the dagInfo.
type FinishMap = VB.Vector Bool

-- Undirected edged of Dagknot
type LinkMap = VB.Vector [Int]

-- Eqivalence class
type VarMap = VB.Vector (Maybe Int)

-- order in which substituitons have been found
-- only setEqCls can add to this type
type OrdVar = [(Int, Int)]


-- ****************************************************************************
-- Boiler plate  
-- ****************************************************************************

finish :: forall s . (VBM.MVector s (Maybe Int), VBM.MVector s Bool,
          VBM.MVector s [Int]) -> Int -> (TermMap, ParMap)
          -> OrdVar -> Int -> ST s (OrdVar)
finish infoData0@(varMap0, finMap0, _) nVar
       dag@(termMap, parMap) ordVar0 r = do
  rFin <- (VBM.unsafeRead) finMap0 r
  if rFin -- already processed
  then return  ordVar0 
  else do
      setEqCls' varMap0 r r
      retVal <- procStack infoData0 [r] ordVar0
      VBM.write finMap0 r True -- r must be set Finished here
      return retVal
  where
    procStack :: forall s . (VBM.MVector s (Maybe Int), VBM.MVector s Bool,
                 VBM.MVector s [Int]) -> [Int] -> OrdVar -> ST s OrdVar
    procStack _ [] ordVar1 = return $ ordVar1
    procStack infoData1@(varMap1, finMap1, linkMap1) (s:stackS) ordVar1 = do
      homogenous
      ordVar2 <- callPar
      stackOut <- procLinks
      ordVarOut <- procRes linkMap1 finMap1 ordVar2
      -- call procStack for new stack content
      procStack infoData1 stackOut ordVarOut 
      where
        -- apply finish to fathers of s
        callPar = foldM (finish infoData1 nVar dag) ordVar1 $ (VB.!) parMap s
        procLinks = foldM (procLinkAux varMap1) stackS =<< VBM.read linkMap1 s
        -- process s itself
        procRes :: forall s .
          VBM.MVector s [Int] -> VBM.MVector s Bool -> OrdVar ->  ST s OrdVar
        procRes linkMap2 finMap2 ordVar3 = 
          -- if s is a function, r must be a function
          case (s == r, s >= nVar) of
        -- r musn't be set Finished here 
          (True, _) -> return ordVar3
        -- s is fun -> create unidirected edges in coresponding sons of s and ra
          (False, True) -> do 
            let sonPairS  = uncurry zip . both (termGetSon . idxTermMap) $ (s,r)
            mapM_ (setLink linkMap2) sonPairS
            VBM.write finMap2 s True 
            return ordVar3
              where -- todo add zip'
                zip' :: [Int] -> [Int] -> [(Int,Int)]
                zip' (a:as) (b:bs) = (a,b): zip' as bs
                zip' [] [] = []
                zip' _ _ = throwNoUnifierException r
                           "different number of Parameters for the same function"
        -- s is var; add s to ordVar
          (False, False) -> do
            VBM.write finMap2 s True  
            return ((s,r):ordVar3)
        -- Check, error if curKnot and fst are Functions with a different Symbol
        homogenous :: ST s ()
        homogenous = 
          if s >= nVar && -- if s is Fun, a must be Fun
          ((termGetName . idxTermMap $ s )  /=
          (termGetName .  idxTermMap $ r ))
          then throwNoUnifierException r "no unificator: homogenous check failed"
          else return ()
    -- process link of s, add r to eqCls and linked Knot to Stack 
    procLinkAux :: forall s . VBM.MVector s (Maybe Int)
                   -> [Int] -> Int -> ST s [Int]
    procLinkAux varMap2 stkS link = do
      linkFin <- (VBM.read) varMap2 link
      if (Just r) == linkFin
      then return stkS -- no update
      else do
        setEqCls' varMap2 link r
        return $ ((link:stkS))
    idxTermMap :: Int -> XTerm
    idxTermMap idx = (VB.!) termMap $ idx - nVar


-- applies dagidx of every function to its children
getParentNodes :: TermMap -> Int -> Int -> ParMap
getParentNodes termMap nVar nTerm = ST.runST $ do
  pNodesM <- VBM.replicate (nVar + nTerm) []
  VB.imapM_ (aux pNodesM) termMap
  pNodesF <- VB.unsafeFreeze pNodesM
  return pNodesF
  where
    -- aux :: forall s . VBM.MVector s [Int] -> Int -> RExpr -> ST.ST s ()
    aux pNodes idx (XTerm _ childS) =
      CC.when (idx /= nTerm) $ mapM_ (VBM.modify pNodes (idx+nVar:)) childS


-- ****************************************************************************
-- finish auxilary Functions

-- Error if EquCls is not Null
-- updates OrdVar if new Equivalence Class is set
setEqCls' :: forall s . VBM.MVector s (Maybe Int) -> Int -> Int -> ST s ()
setEqCls' varMap idx eqClsIn = do
  idxEq <- (VBM.read) varMap idx
  case idxEq of
   (Just _) ->
     throwNoUnifierException idx "setEqCls': no unificator: Pointer is not Null"
   Nothing -> do 
     -- new eqCls is added for knot
     VBM.write varMap idx (Just eqClsIn)
     return $ ()

-- creates undirected edges in both knots between each other
setLink :: forall s .  VBM.MVector s [Int] -> (Int, Int) -> ST s ()
setLink linkMap (k1, k2) = do {aux k1 k2; aux k2 k1; return ()}
  where
    aux k1 k2 = VBM.modify linkMap (k2:) k1-- adds edge in knot 1 to knot 2


-- **************************************1**************************************
-- PostProc
type RefMap = VB.Vector IXExpr

makeRefMap :: IOrdSubs -> RefMap
makeRefMap ordSubs = ST.runST $ do
  refMap <- VBM.replicate (nVar + VB.length termMap) (IXRef (-1))
  VB.imapM_ (addRef refMap) varMap
  refMapF <- VB.unsafeFreeze refMap
  return refMapF
  where
    nVar = ss_nVar ordSubs
    termMap = ss_termMap ordSubs
    varMap = ss_eqCls ordSubs
    idxTermMap :: Int -> XTerm
    idxTermMap idx = (VB.!) termMap $ idx - nVar
    -- adds knot to RefMap, recursive Calls for Knots in Substitution
    addRef :: forall s . VBM.MVector s IXExpr -> Int -> (Maybe Int) -> ST s ()
    addRef _ idx Nothing = throwNoUnifierException idx "no eq Class"
    addRef refMapIn idx (Just eqCls) = do
      -- check if alredy in RefMap
      isInit <- VBM.read refMapIn idx 
      if isInit /= (IXRef (-1))
        then return ()
        else
        case eqCls < nVar of -- Var is substituted by itself
          True ->
            if eqCls == idx
            then do VBM.write refMapIn idx (IXVar idx)
                    return ()
            -- computes Value of ordSubNum before adding reference to that value
            else do addRefAux refMapIn eqCls 
                    VBM.write refMapIn idx =<< VBM.read refMapIn eqCls
                    return ()
          -- Adds reference from Var to Func, then calls addref for Func.                  
          False -> do VBM.write refMapIn idx (IXRef eqCls)
                      addRefAux refMapIn eqCls
                      return ()
    addRefAux :: forall s . VBM.MVector s IXExpr -> Int -> ST s()
    addRefAux refMapIn idx = do
      case idx < nVar of
        True -> do addRef refMapIn idx $ (VB.!) varMap idx
                   return ()
        False -> do
          let (XTerm name sonS) = idxTermMap idx
          -- calls addReff for sons of Fun before adding reference for Fun
          mapM_ (addRefAux refMapIn) sonS
          sonRefS <- mapM (VBM.read refMapIn) sonS
          VBM.write refMapIn idx (IXFunc name sonRefS) 
          return ()


-- ****************************************************************************
-- UTerm to IExpr

{-
toIExp :: (UTerm t s v, UTerm t s v) -> (IExpr,IExpr)
toIExp =
  where
    aux :: (Int, Int, HMap v Int, HMap s Int, IExpr) -> (UTerm t s v)
      -> (HMap v Int, HMap s Int, IExpr)
    aux (nextVar, nextFun, vMap, sMap, iEx) uTerm =
      case getSym uTerm of
        Left  name -> case HMap.lookup name vMap of
          Nothing -> (nextVar+1, nextFun, HMap.insert name nextVar vMap, sMap, IVar nextVar)
          Just num -> (nextVar, nextFun, vMap, sMap, IVar num)
        Right name -> case HMap.lookup name of
          Nothing -> foldl'
          Just num -> 
-}
   

-- ****************************************************************************
-- core Functions         

-- XOrdSubs = shared ordered Subs
-- Note: For variables and functions a unique number space is used. The
-- indexes 0..nVar-1  refert to the variables with the corresponding number
-- and the indexes nVar..nVar+nFunc-1 to terms

data UnifyException = UnifyException String
  deriving (Eq,Show)

instance Exception UnifyException where
  -- nothing to do

throwNoUnifierException :: Int -> String -> a
throwNoUnifierException idx str =
  throw $ UnifyException $ str ++ " in index " ++ show idx ++ "."

data IOrdSubs = IOrdSubs {
  ss_nVar :: Int,
  -- nVar entries. Index is Varidx, maps to varNo or funcno
  ss_varMap :: [({-varNo-}Int, {-var & termNo-} Int)],
  ss_eqCls :: VarMap,
  -- nTerm entries:
  ss_termMap :: VB.Vector XTerm
 } deriving (Eq, Show, Generic)
instance NFData IOrdSubs

checkResult :: ITask -> RefMap -> Bool
checkResult (_,_,task) refMap = uncurry res task
  where
    -- compare sons if function names are equal, works for IExpr and IXExpr
--    checkSon :: (a -> a -> Bool) -> 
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
    
    

iunify :: ITask -> Either String IOrdSubs
iunify task@(nVar,nTerm,_) = 
  let (lft, rgt, termMap) = uncurry3 makeDag task
      lenTM = nVar + nTerm -- VB.length termMap      
      pNodes = getParentNodes termMap nVar nTerm      
  in case pureTry (ST.runST $ do
      -- Initiate Infodata Mutable Vectors
      varMap  <- VBM.replicate (lenTM) Nothing
      finMap  <- VBM.replicate (lenTM) False
      linkMap <- VBM.replicate (lenTM) []
      -- lft, rgt are the roots of the two expr trees
--      let [lft, rgt] = termGetSon . (VB.!) termMap $ lenTM -nVar
      setLink linkMap (lft, rgt) -- Creates undirected edge between two roots
      -- call finish first for Func Knots expcept dummy root knot
      ordVar <- foldM (finish (varMap, finMap, linkMap) nVar (termMap, pNodes))
                [] [(lenTM-1),(lenTM-2)..0]
      varMapF <- VB.unsafeFreeze $ VBM.take nVar varMap
      return (ordVar, varMapF)
      ) of
    Left e -> case fromException e of
      Just (UnifyException text) -> Left text
      _ -> throw e
    Right (ordVar,varMapF) -> Right (IOrdSubs nVar ordVar varMapF termMap)



