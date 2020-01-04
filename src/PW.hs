import Expr
import Dag
import Finish
import PostProc
import TestCases

import Data.Tuple.Extra(second)
import Control.Monad
import qualified Data.IntMap.Strict as IntMap -- testing only
import qualified Data.HashMap.Strict as HMap  -- testing only

main :: IO()
main = do
  let e = Var "x"
  let test_a = Fun "A" [Fun "B" [Var "v"], Fun "C" [Var "u", Var "v"]]
  let test_b = Fun "A" [Fun "B" [Var "w"], Fun "C" [Var "w", Fun "D" [Var "x", Var "y"]]]
  let test_c = Fun "D" [Var "x", Var "y"]
  let test_d = Fun "A" [Fun "B" [Var "r"], Fun "C" [Var "u", Var "v"]]
  let test_e = Fun "A" [Fun "B" [Var "s"], Fun "C" [Var "v", Fun "D" [Var "r", Var "y"]]]  
  --let dagOut@(intMax, dag) = uncurry makeDag $ getTestCase 0
  --let idxToEqCls = postProc dag . finishMain $ dagOut
--  mapM_ (putStrLn . show ) $ IntMap.toList dag
  
--  putStrLn $ makeDot dag intMax
  putStrLn . show $ runPW $ getTestCase 0


-- 
runPW :: (Expr, Expr) -> [(Expr, Expr)]
runPW task =
  if checkResult task subs
         then subs
         else error "exception: result is no unification"
  where
    dagInfoT = uncurry makeDag task
    subs = postProc (snd dagInfoT) . finishMain $ dagInfoT

{-
timePW :: Int -> (Expr, Expr) -> [(Expr, Expr)]
timePW num task =
  case num of
    1 -> dagInfoT
    2 -> idxToEqCls
    3 -> subs
    4 -> if checkResult task subs
         then subs
         else error "exception: result is no unification"
  where
    dagInfoT = uncurry makeDag task
    idxToEqCls = finishMain $ dagInfoT
    subs = postProc (snd dagInfoT) . idxToEqCls
-}
