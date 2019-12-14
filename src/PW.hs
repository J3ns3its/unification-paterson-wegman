import Expr
import Dag

import qualified Data.IntMap.Strict as IntMap -- testing only
import qualified Data.HashMap.Strict as HMap  -- testing only

main :: IO()
main = do
  let e = Var "x"
  let test_a = Fun "A" [Fun "B" [Var "v"], Fun "C" [Var "u", Var "v"]]
  let test_b = Fun "A" [Fun "B" [Var "w"], Fun "C" [Var "w", Fun "D" [Var "x", Var "y"]]]
  let test_c = Fun "D" [Var "x", Var "y"]
  let (intMax, dag) = makeDag test_c test_c
--  mapM_ (putStrLn . show ) $ IntMap.toList dag
  putStrLn $ makeDot dag intMax
