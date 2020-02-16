import Expr
import Dag
import Finish
import PostProc
import TestCases
import Unify
import IUnify

import qualified Data.Vector                 as VB
import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import System.Environment (getArgs)
import Criterion.Main
import Data.Tuple.Extra(second)
import Control.Monad
import Data.Either.Combinators
import qualified Data.IntMap.Strict as IntMap -- testing only
import qualified Data.HashMap.Strict as HMap  -- testing only

main :: IO()
main = do
  args <- System.Environment.getArgs
  case args of
    ["?"] -> putStrLn $ "Help for non-criterion command line:\n" ++
             "dbg - run current debug test case\n"

    ["regtst"] -> regTest
--  mapM_ (putStrLn . show ) $ IntMap.toList dag
--  let (intMax, dag) = makeDag $ getTestCaseN 0 4
--  putStrLn $ makeDot dag intMax
    
    ["dbg"] -> do
      putStrLn $ show $ getTestCaseI 0
      task = getTestCaseI 0      
--      let dag = (makeDag (getTestCaseI 0) 5 7)
--      putStrLn . show . VB.toList . makeRefMap 5 7 dag . snd . finishMain 5 $ dag
      -- putStrLn $ show $ mapRight IntMap.toList $ runPWRef $ getTestCaseN 0 4
{-
    _ ->  defaultMain [
            bgroupAux "makedag" dagInfoT nList,
            bgroupAux "ordered subs" ordSubs nList,
            bgroupAux "unordered subs" unordSubs nList
            ]
                   
        where 
          dagInfoT = uncurry makeDag . getTestCaseN 0
          ordSubs = finishMain . dagInfoT
          unordSubs = (\n -> postProc (snd $ dagInfoT n) . ordSubs $ n)
          nList = [12,25,50,100,200]
     
-}

-- creates benchmark
-- the function is applied to testCases the size of different n
bgroupAux :: NFData a => String -> (Int -> a) -> [Int] -> Benchmark
bgroupAux name fun nList =
  bgroup name $ map aux nList
  where
    aux ::  Int -> Benchmark
    aux n = bench (show n) $ nf fun n


-- ****************************************************************************
regTest :: IO()
regTest = do
  doTestEx "tst0" $ getTestCase 0
  doTestEx "tst1" $ getTestCase 1
  doTestEx "tst2" $ getTestCase 2
  doTestEx "tst3" $ getTestCase 3
  doTestEx "tstN0"$ getTestCaseN 0 4
  doTestEx "tstN1"$ getTestCaseN 1 4
  doTestEx "tstN2"$ getTestCaseN 2 4
  doTestEx "tstN6"$ getTestCaseN 6 4
  doTestEx "tstN3"$ getTestCaseN 3 4 -- fails due to homogenious check
  doTestEx "tstN5"$ getTestCaseN 5 4 -- fails due to homogenious check
  
  doTestEx "tst4" $ getTestCase 4 -- fails due to parentsCnt check, could
                                -- also fail due to occurence check
  doTestEx "tst5" $ getTestCase 5 --
  
  doTestEx "tstN4-4"$ getTestCaseN 4 4 -- fails due to occurence check
  doTestEx "tstN4-1"$ getTestCaseN 4 1 -- fails due to occurence check

doTestEx :: String -> (Expr, Expr) -> IO()
doTestEx = undefined

-- ****************************************************************************
--  computes subsitutions for a pair of Expressions


{-
runPW :: (Expr, Expr) -> Either String [(Expr, Expr)]
runPW task = either Left doCheck $ subs
  where   
    dagInfoT = makeDag task
    subs = mapRight (postProc (snd dagInfoT)) . finishMain $ dagInfoT
    doCheck s = if checkResult task s then Right s else Left $ "Solution Check failed. Computed result: " ++ show s

runMaybePW :: (Expr, Expr) -> Maybe [(Expr, Expr)]
runMaybePW task = either (\_ -> Nothing) doCheck $ subs
  where   
    dagInfoT =  makeDag task
    subs = mapRight (postProc (snd dagInfoT)) . finishMain $ dagInfoT
    doCheck s = if checkResult task s then Just s else Nothing

--  computes subsitutions for a pair of Expressions
runPWRef :: (Expr, Expr) -> Either String RefMap
runPWRef task = subs
  where   
    dagInfoT = makeDag task
    subs = mapRight (makeRefMapInit (snd dagInfoT)) . finishMain $ dagInfoT
 -}
