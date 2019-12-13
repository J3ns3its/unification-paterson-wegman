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
  putStrLn $ show test_a
  putStrLn $ show test_b

  putStrLn $   show $ makeDag test_c 0 IntMap.empty HMap.empty
