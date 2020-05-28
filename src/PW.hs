-- import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import System.Environment (getArgs)
import Criterion.Main
import Data.Tuple.Extra(both, second, uncurry3)
-- import Control.Monad
import Data.Either.Combinators
-- import qualified Data.IntMap.Strict as IntMap -- testing only
-- import qualified Data.HashMap.Strict as HMap  -- testing only
import qualified Data.Vector                 as VB

import IUnify
import UTerm
import ExampleUTerm
import TestCases
import Unify

main :: IO()
main = do
  args <- System.Environment.getArgs
  case args of
    ["?"] -> putStrLn $ "Help for non-criterion command line:\n" ++
             "dbg - run current debug test case\n" ++
             "regtest - run regression tests\n"

    ["regtest"] -> regTest
    
    ["dbg"] -> do

--      let task = both sTermToUTerm $ getTestCase 0
--      putStrLn . show . mapRight (map $ second uTermToSTerm) . uncurry utUnify $ task

      let task@(nVar,termA,termB) = getTestCaseI 2
      putStrLn . show . mapRight ixNosToIVNos . runPW $ task      
--      putStrLn . uncurry3 makeDot $ task
    _ ->  defaultMain [
            bgroupAux "Imakedag" dagInfoT nList,
            bgroupAux "Iordered sub" ordSub nList,
            bgroupAux "Inonordered sub" nonordSub nList,
            bgroupAux "IresCheck" resCheck nList,
            bgroupAux "UTpps" utSub utList,
            bgroupAux "UTtesUnify" tesSub utList,
            bgroupEnvTestCase 0 nList,
            bgroupEnvTestCase 1 nList,
            bgroupEnvTestCase 2 nList,
            bgroupEnvTestCase 3 nList,
            bgroupEnvTestCase 4 nList,
            bgroupEnvTestCase 5 nList,                        
            bgroupEnvTestCase 6 nList
            ]
        where
          task = getTestCaseN 0
          utSub = (mapRight (map $ second uTermToSTerm) .
                   uncurry utUnify . both sTermToUTerm . task)
          tesSub = (unify . (\y -> [y]) . task)
          taskI = getTestCaseIN 4
          dagInfoT = uncurry3 makeTermMap . taskI
          ordSub = uncurry3 iunify . taskI
          nonordSub = mapRight iPostProcess . uncurry3 iunify . taskI
          resCheck = runPW . taskI
          nList = [10,18,32,56,100,178,316,562,1000,1155,1334,1540,1778,2054,2371,2738,3162,3651,4217,4870,5623,6494,7499,8660,10000]-- [10,100,1000,10000,100000]

          utList = [1..30]

-- ****************************************************************************
bgroupEnvTestCase ::Int -> [Int] -> Benchmark
bgroupEnvTestCase tstNo nList =
  bgroup ("TC" ++ show tstNo) [
    bgroupEnv "runMkDag" id runMkDag            tstNo nList,
    bgroupEnv "runUnify" id (uncurry3 iunify)   tstNo nList,
    bgroupEnv "runPP"  (uncurry3 iunify)
                       (mapRight iPostProcess)  tstNo nList,
    bgroupEquiv                                 tstNo nList,
    bgroupEnv "runPW"    id runPW               tstNo nList
    ]

bgroupEnv :: (NFData a, NFData b) =>
             String -> (ITask -> a) -> (a -> b) -> Int -> [Int]
          -> Benchmark
bgroupEnv name preProcess funToTest tstNo nList =
  bgroup name $ map (\n -> env (return $ preProcess . getTestCaseIN tstNo $  n) $ aux n) nList
  where
    -- aux ::  NFData a => Int -> (a -> Benchmark)
    aux n = bench (show tstNo ++ "_" ++ show n) . nf funToTest

bgroupEquiv :: Int -> [Int] -> Benchmark
bgroupEquiv tstNo nList =
  bgroup "runEquiv" $ map (\n -> env (envEquiv n) (aux n)) nList
  where
    envEquiv :: Int -> IO(ITask, Either String IXNonOrdSub)
    envEquiv n = do
      let task = getTestCaseIN tstNo n
      return (task, mapRight iPostProcess . uncurry3 iunify $ task)
    aux ::  Int -> ((ITask, Either String IXNonOrdSub) -> Benchmark)
    aux n ~((_, termA, termB), subs) =
      bench (show tstNo ++ "_" ++ show n) $ nf (mapRight (\s -> iEquiv s termA termB)) subs
     
-- creates benchmark
-- the function is applied to testCases the size of different n
bgroupAux :: NFData a => String -> (Int -> a) -> [Int] -> Benchmark
bgroupAux name fun nList =
  bgroup name $ map aux nList
  where
    aux ::  Int -> Benchmark
    aux n = bench (show n) $ nf fun n


bgroupAux' :: NFData a => String -> (Int -> a) -> [Int] -> Benchmark
bgroupAux' name fun nList =
  bgroup name $ map aux nList
  where
    aux ::  Int -> Benchmark
    aux n = bench (show n) $ nf fun n


-- ****************************************************************************
regTest :: IO()
regTest = do
  doTestEx "tst0\t" True $ getTestCaseI 0
  doTestEx "tst1\t" True $ getTestCaseI 1
  doTestEx "tst2\t" True $ getTestCaseI 2
  doTestEx "tst3\t" True $ getTestCaseI 3
  doTestEx "tst4\t" False $ getTestCaseI 4 -- fails due to parentsCnt check, could
  doTestEx "tst5\t" False $ getTestCaseI 5 -- also fail due to occurence check

  doTestEx "tstN0\t" True $ getTestCaseIN 0 4
  doTestEx "tstN1\t" True $ getTestCaseIN 1 4
  doTestEx "tstN2\t" True $ getTestCaseIN 2 4
  doTestEx "tstN6\t" True $ getTestCaseIN 6 4
  doTestEx "tstN3\t" False $ getTestCaseIN 3 4 -- fails due to homogenious check
  doTestEx "tstN4-4\t" False $ getTestCaseIN 4 4 -- fails due to occurence check 
  doTestEx "tstN4-1\t" False $ getTestCaseIN 4 1 -- fails due to occurence check 
  doTestEx "tstN5\t" False $ getTestCaseIN 5 4 -- fails due to homogenious check

  doUTestEx "UtstN5\t" True $ getTestCase 0 
  doUTestEx "Utst1\t" True $ getTestCase 1
  doUTestEx "Utst2\t" True $ getTestCase 2
  doUTestEx "Utst3\t" True $ getTestCase 3
  doUTestEx "Utst4\t" False $ getTestCase 4 -- occurence check fails
  doUTestEx "Utst5\t" False $ getTestCase 5 -- also fails due to occurence check
  
doTestEx :: String -> Bool -> ITask -> IO()
doTestEx str shouldRes task = do
  let testSucess = case shouldRes == (isRight . runPW $  task) of
        True -> "Test Successful"
        False -> "Test Failed"
  putStrLn $ "Regtest " ++ str ++ " : " ++ testSucess

doUTestEx :: String -> Bool -> (STerm,STerm) -> IO()
doUTestEx str shouldRes task = do
  let testSucess = case shouldRes == (isRight . uncurry utUnify . both sTermToUTerm $ task) of
        True -> "Test Successful"
        False -> "Test Failed"
  putStrLn $ "Regtest " ++ str ++ " : " ++ testSucess  

-- ****************************************************************************
runMkDag :: ITask -> (Int, Int, TermMap)
runMkDag = uncurry3 makeTermMap

runPW :: ITask -> Either String IXNonOrdSub
runPW task@(_, termA, termB) = either Left doCheck $ sub
  where   
    sub = mapRight iPostProcess . uncurry3 iunify $ task 
    doCheck s =
      if iEquiv s termA termB
      then Right s
      else Left $ "Solution Check failed. Computed result: " ++ show s


