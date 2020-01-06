import Expr
import Dag
import Finish
import PostProc
import TestCases
import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq

import Criterion.Main
import Data.Tuple.Extra(second)
import Control.Monad
import qualified Data.IntMap.Strict as IntMap -- testing only
import qualified Data.HashMap.Strict as HMap  -- testing only

main :: IO()
main = defaultMain [
  bgroupAux "makedag" dagInfoT nList,
  bgroupAux "ordered subs" ordSubs nList,
  bgroupAux "unordered subs" unordSubs nList
  ]
                   
  where 
    dagInfoT = uncurry makeDag . getTestCaseN 0
    ordSubs = finishMain . dagInfoT
    unordSubs = (\n -> postProc (snd $ dagInfoT n) . ordSubs $ n)
    nList = [10,20,30,40,50]
    
--  mapM_ (putStrLn . show ) $ IntMap.toList dag
  
--  putStrLn $ makeDot dag intMax
--  putStrLn . show $ runPW $ getTestCase 0

-- creates benchmark
-- the function is applied to testCases the size of different n
bgroupAux :: NFData a => String -> (Int -> a) -> [Int] -> Benchmark
bgroupAux name fun nList =
  bgroup name $ map aux nList
  where
    aux ::  Int -> Benchmark
    aux n = bench (show n) $ nf fun n


  
--  computes subsitutions for a pair of Expressions
runPW :: (Expr, Expr) -> [(Expr, Expr)]
runPW task =
  if checkResult task subs
  then subs
  else error "exception: result is no unification"
  where   
    dagInfoT = uncurry makeDag task
    subs = postProc (snd dagInfoT) . finishMain $ dagInfoT

