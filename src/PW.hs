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
import Data.Either.Combinators
import qualified Data.IntMap.Strict as IntMap -- testing only
import qualified Data.HashMap.Strict as HMap  -- testing only

main :: IO()
main = do
  {-
  defaultMain [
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
--  mapM_ (putStrLn . show ) $ IntMap.toList dag
--  let (intMax, dag) = makeDag $ getTestCaseN 0 2
--  putStrLn $ makeDot dag intMax

  putStrLn $ show  $ runPW $ getTestCase 2
--  putStrLn $ show  $ finishMain . makeDag $ getTestCaseN 0 2  
  


-- creates benchmark
-- the function is applied to testCases the size of different n
bgroupAux :: NFData a => String -> (Int -> a) -> [Int] -> Benchmark
bgroupAux name fun nList =
  bgroup name $ map aux nList
  where
    aux ::  Int -> Benchmark
    aux n = bench (show n) $ nf fun n


  
--  computes subsitutions for a pair of Expressions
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
