module TestCases (
  getTestCase,
  getTestCaseN,
  getTestCaseI,
  getTestCaseIN  
  ) where
import Unify(SExpr(..))
import IUnify
import Data.Tuple.Extra(both)

-- ****************************************************************************
-- Test
-- ****************************************************************************
getTestCase :: Int -> (SExpr, SExpr)
getTestCase no = case no of
  -- Working Example from Paterson Wegmann, 1976
  --  u ->D(x, y)
  --  v ->D(x, y)
  --  w ->D(x, y)
  --  x ->x
  --  y ->y
  0 -> ( (Fun "A" [Fun "B" [Var "v"], Fun "C" [Var "u", Var "v"]]),
         (Fun "A" [Fun "B" [Var "w"],
                    Fun "C" [Var "w", Fun "D" [Var "x", Var "y"]]]) )

  -- Example 1 from Paterson Wegmann, 1976
  --   x1 -> G(G(x3)),
  --   x2 -> G(x3)
  --   x3 -> x3
  1 -> ( (Fun "F" [Var "x1", Var "x2"]),
         (Fun "F" [Fun "G" [Var "x2"], Fun "G" [Var "x3"]]) )

  -- Dennis de Champeaux page 81:
  -- Substitution:                     Equivalence Classes:
  --   x1 ->x1                          11:P--7:P
  --   x2 ->h(x1, x1)                   y3--x3--10:h(y2,y2)--3:h(x2,x2)
  --   x3 ->h(h(x1, x1), h(x1, x1))     y2--9:h(y1,y1)
  --   y1 ->x1                          x2--1:h(x1,x1)
  --   y2 ->h(x1, x1)                   x1--y1
  --   y3 ->h(h(x1, x1), h(x1, x1))
  2 -> ( (Fun "P" [Fun "h" [Var "x1", Var "x1"],
                    Fun "h" [Var "x2", Var "x2"],
                    Var "y2",
                    Var "y3",
                    Var "x3"]),
         (Fun "P" [Var "x2",
                    Var "x3",
                    Fun "h" [Var "y1", Var "y1"],
                    Fun "h" [Var "y2", Var "y2"],
                    Var "y3"]) )
  -- Dennis de Champeaux page 87:
  --   x = g(g(a))
  --   y = g(a)
  --   y = a
  3 -> ( (Fun "P" [Var "x", Var "x", Var "x"]),
         (Fun "P" [Fun "g" [Fun "g" [Fun "a" []]],
                    Fun "g" [Fun "g" [Var "z"]],
                    Fun "g" [Var "y"]]) )

  -- Example 2 from Paterson Wegmann, 1976
  -- Expected result: occurence check failed
  4 -> ( (Var "x1"), (Fun "G" [Var "x1"]) )  
                
  -- Jens 12.01.2020
  5 -> ( Fun "F" [Var "x1"], Fun "F" [Fun "F" [Var "x1"]])
                
  _ -> error $ "Assert failed! " ++ show no



-- ****************************************************************************
getTestCaseN :: Int -> Int -> (SExpr, SExpr)
getTestCaseN tstNr n = case tstNr of
  -- Example 3 from Paterson Wegmann, 1976
  0 -> ( (Fun "E" [(Fun "F" [varx i, varx i]) | i <- [1..n] ]),
         (Fun "E" [varx i | i <- [2..n+1] ]) )

  -- Mueller page 39
  1 -> ( (Fun "F" [varx i | i <- [1..n]]),
         (Fun "F" [(Fun "G" [varx i, varx i]) | i <- [0..n-1]]) )

  -- Mueller page 40
  2 -> ( (Fun "F" [(Fun "P" [varx i | i <-[1..n]]),
                    (Fun "Q" [varx i | i <-[1..n]])]),
         (Fun "F" [(Fun "P" [(Fun "G" [varx i, varx i]) | i <- [0..n-1]]),
                    (Fun "Q" [(Fun "G" [varx i, varx i]) | i <- [0..n-1]])]) )
                      
  -- Mueller page 41 - not unificable due to different function symbols
  3 -> ( (Fun "F" $ [varx i | i<-[1..n-1]] ++ [Fun "H" []]),
         (Fun "F" [(Fun "G" [varx i, varx i]) | i <- [0..n-1]]) )
                      
  -- Mueller page 42 - not unificable due to failed occurence check
  4 -> ( (Fun "F" [Var "x", funcGN n [Var "x"], Var "x"]),
         (Fun "F" [funcGN n [Var "y"], Var "y", Var "y"]) )
                      
  -- Mueller page 43 - not unificable due to different function symbols
  5 -> ( (Fun "F" [varx i | i <- [1..n]]),
         (Fun "H" [(Fun "G" [varx i, varx i]) | i <- [0..n-1]]) )

  -- unificable
  6 -> ( (Fun "F" [funcGN n [Var "x"]]),
         (Fun "F" [funcGN n [Var "y"]]) )
                      
  _ -> error $ "Assert failed! " ++ show n
  where
    varx i = Var ('x' : show i)

    funcGN :: Int -> [SExpr] -> SExpr
    funcGN i childs
      | i == 1 = (Fun "G" childs)
      | otherwise = (Fun "G" [ funcGN (i-1) childs ])


-- ****************************************************************************

getTestCaseI :: Int -> (Int,Int,(IExpr, IExpr))
getTestCaseI no = case no of
  --  5 Var, 7 fun
  -- Working Example from Paterson Wegmann, 1976
  --  0 ->8(3, 4) 
  --  1 ->8(3, 4)
  --  2 ->8(3, 4)
  --  3 ->3
  --  4 ->4
  --  9  -> D
  --  10 -> C
  --  5  -> B
  --  11 -> A
  0 -> (5,7,((IFunc a [IFunc b [IVar 1], IFunc c [IVar 0, IVar 1]]),
         (IFunc a [IFunc b [IVar 2],
                    IFunc c [IVar 2, IFunc d [IVar 3, IVar 4]]])))
    where
      [a,b,c,d] = map (negate . fromEnum) "ABCD"
  _ -> getTestCaseI 0

getTestCaseIN :: Int -> Int -> ITask -- (Int,Int,(IExpr, IExpr))
getTestCaseIN no n = case no of
  0 -> (n+1, n+2,((IFunc e [(IFunc f [varx i, varx i]) | i <- [0..n-1] ]),
        (IFunc e [varx i | i <- [1..n] ])))
    where
        (e,f) = both (negate . fromEnum) ('E', 'F')
  _ -> error $ "assert Failed! getTestCaseIN " ++ show n
  where
    varx i = IVar i
