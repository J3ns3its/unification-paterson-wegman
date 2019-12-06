import Expr

main :: IO()
main = do
  let e = Var "x"
  let test_a = Fun "A" [Fun "B" [Var "v"], Fun "C" [Var "u", Var "v"]]
  let test_b = Fun "A" [Fun "B" [Var "w"], Fun "C" [Var "w", Fun "D" [Var "x", Var "y"]]]
  putStrLn $ show test_a
  putStrLn $ show test_b

