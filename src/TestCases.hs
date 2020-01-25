module TestCases(
getTestCase,
getTestCaseN
 ) where

import Expr


getTestCase :: Int -> (Expr, Expr)
getTestCase caseNum =
  case caseNum of
    -- from Peterson Wegman, 1976
    0 -> (Fun "A"
           [Fun "B" [Var "v"],
            Fun "C" [Var "u", Var "v"]],
          Fun "A"
           [Fun "B" [Var "w"],
            Fun "C"
              [Var "w",
               Fun "D" [Var "x", Var "y"]]])
    -- example 1 from Dennis, 1984   
    1 -> (Fun "P"
           [Fun "G" [Var "x"],
            Fun "G" [Var "x"]],
          Fun "P"
           [Fun "G" [Var "a"],
            Fun "G" [Var "a"]])
    -- own example
    2 -> (Fun "F" [Var "x"],
          Fun "F"
           [Fun "F" [Var "x"]])
          -- own example
    3 -> (Var "x",
          Fun "F" [Var "x"])
    4 -> (Fun "F"
           [Fun "F" [Var "x"]],
          Fun "F" [Var "x"])         
    _ -> error "exception: no such testcase exists."

-- testcase is created with the complexity n
getTestCaseN :: Int -> Int -> (Expr, Expr)
getTestCaseN caseNum n =
  case caseNum of
    -- Example 3 from Peterson Wegman, 1976
    0 -> ((Fun "E" [(Fun "F" [varx i, varx i]) | i <- [1..n] ]),
          (Fun "E" [varx i | i <- [2..n+1] ]) )
    _ -> error "exception: no such testcase exists."
    where varx i = Var ('x' : show i)

