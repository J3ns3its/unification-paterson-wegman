
-- import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import System.Environment (getArgs)
import Criterion.Main
import Data.Tuple.Extra(both)
-- import Control.Monad
import Data.Either.Combinators
-- import qualified Data.IntMap.Strict as IntMap -- testing only
-- import qualified Data.HashMap.Strict as HMap  -- testing only
-- import qualified Data.Vector                 as VB
import Unify
import TestCases
import IUnify

main :: IO()
main = do
  args <- System.Environment.getArgs
  case args of
    ["?"] -> putStrLn $ "Help for non-criterion command line:\n" ++
             "dbg - run current debug test case\n"

    ["regtest"] -> regTest
    
    ["dbg"] -> do

      let task = both sExprToUTerm $ getTestCase 0
      putStrLn . show . uTermUnify $ task
{-      
      let task@(nVar,_) = getTestCaseI 0
      
      let dag = uncurry makeTermMap task
      putStrLn $ makeDot nVar dag
-}      
--      putStrLn . show . uncurry3 makeTermMap $ task
--      putStrLn . show . runPW $ task      
      
    _ ->  defaultMain [
            bgroupAux "makedag" dagInfoT nList,
            bgroupAux "ordered subs" ordSubs nList,
            bgroupAux "nonordered subs" nonordSubs nList,
            bgroupAux "resCheck" resCheck nList 
            ]
          
                   
        where
          task = getTestCaseIN 0
          dagInfoT = uncurry makeTermMap . task
          ordSubs = uncurry iunify . task
          nonordSubs = mapRight postProcess . uncurry iunify . task
          resCheck = runPW . task
          nList = [1..20]
     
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

doUTestEx :: String -> Bool -> (SExpr,SExpr) -> IO()
doUTestEx str shouldRes task = do
  let testSucess = case shouldRes == (isRight . uTermUnify . both sExprToUTerm $ task) of
        True -> "Test Successful"
        False -> "Test Failed"
  putStrLn $ "Regtest " ++ str ++ " : " ++ testSucess  

-- ****************************************************************************

runPW :: ITask -> Either String IXNonOrdSubs
runPW task = either Left doCheck $ subs
  where   
    subs = mapRight postProcess . uncurry iunify $ task 
    doCheck s =
      if checkResult task s
      then Right s
      else Left $ "Solution Check failed. Computed result: " ++ show s


