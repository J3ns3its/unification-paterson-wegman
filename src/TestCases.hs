{-# LANGUAGE DeriveGeneric #-}
module TestCases (
  ITask,
  STerm(..),
  showITerm,
  getTestCase,
  getTestCaseN,
  getTestCaseI,
  getTestCaseIN
  ) where

import GHC.Generics (Generic)  -- required for deriving NFData
import Control.DeepSeq
import IUnify

type ITask = (Int,ITerm,ITerm)


-- ****************************************************************************
-- STerm
data STerm = Var String | Fun String [STerm]
  deriving (Eq, Generic)
instance NFData STerm

instance Show STerm where
  show (Var str) =
    str
  show (Fun str termS) = str ++ "(" ++ aux termS ++ ")"
    where
      aux :: [STerm] -> String
      aux (term:termS1@(_:_)) = show term ++ ", " ++ aux termS1
      aux [term] = show term
      aux [] = ""

showITerm :: ITerm -> String
showITerm (IVar no) = ('x':) $ show no
showITerm (IFunc no sonS) = name : (aux sonS)
    where
      name :: Char
      name = (toEnum . negate $ no) 
      aux :: [ITerm] -> String
      aux (term:termS1@(_:_)) = showITerm term ++ ", " ++ aux termS1
      aux [term] = showITerm term
      aux [] = ""
 
-- ****************************************************************************
-- Test
-- ****************************************************************************
getTestCase :: Int -> (STerm, STerm)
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
  -- Expected result: occurence check failed  
  5 -> ( Fun "F" [Var "x1"], Fun "F" [Fun "F" [Var "x1"]])
                
  _ -> error $ "Assert failed! " ++ show no



-- ****************************************************************************
getTestCaseN :: Int -> Int -> (STerm, STerm)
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

    funcGN :: Int -> [STerm] -> STerm
    funcGN i childs
      | i == 1 = (Fun "G" childs)
      | otherwise = (Fun "G" [ funcGN (i-1) childs ])


-- ****************************************************************************

getTestCaseI :: Int -> ITask 
getTestCaseI no = case no of
  --  5 Var, 7 fun
  -- Working Example from Paterson Wegmann, 1976
  --  0 ->D(3, 4) 
  --  1 ->D(3, 4)
  --  2 ->D(3, 4)
  --  3 ->3
  --  4 ->4
  0 -> (6,(IFunc a [IFunc b [IVar 1], IFunc c [IVar 5, IVar 1]]),
         (IFunc a [IFunc b [IVar 2],
                    IFunc c [IVar 2, IFunc d [IVar 3, IVar 4]]]))
    where
      [a,b,c,d] = map (negate . fromEnum) "ABCD"
      -- Example 1 from Paterson Wegmann, 1976
  --   x1 -> G(G(x3)),
  --   x2 -> G(x3)
  --   x3 -> x3
  1 -> (nVar, IFunc f [IVar x1, IVar x2],
                  IFunc f [IFunc g [IVar x2], IFunc g [IVar x3]])
    where
      [x1,x2,x3,nVar] = [0..3]
      [f,g] = map (negate . fromEnum) "FG"

  -- Dennis de Champeaux page 81:
  -- Substitution:                     Equivalence Classes:
  --   x1 ->x1                          11:P--7:P
  --   x2 ->h(x1, x1)                   y3--x3--10:h(y2,y2)--3:h(x2,x2)
  --   x3 ->h(h(x1, x1), h(x1, x1))     y2--9:h(y1,y1)
  --   y1 ->x1                          x2--1:h(x1,x1)
  --   y2 ->h(x1, x1)                   x1--y1
  --   y3 ->h(h(x1, x1), h(x1, x1))
  2 -> (nVar, IFunc p [IFunc h [IVar x1, IVar x1],
                    IFunc h [IVar x2, IVar x2],
                    IVar y2,
                    IVar y3,
                    IVar x3],
                  IFunc p [IVar x2,
                    IVar x3,
                    IFunc h [IVar y1, IVar y1],
                    IFunc h [IVar y2, IVar y2],
                    IVar y3])
    where
      [x1,x2,x3,y1,y2,y3,nVar] = [0..6]
      [h,p] = map (negate . fromEnum) "HP"
        
  -- Dennis de Champeaux page 87:
  --   x = g(g(a))
  --   y = g(a)
  --   z = a
  3 -> (nVar, IFunc p [IVar x, IVar x, IVar x],
                  IFunc p [IFunc g [IFunc g [IFunc a []]],
                           IFunc g [IFunc g [IVar z]],
                           IFunc g [IVar y]] )
    where
      [x,y,z,nVar] = [0..3]
      [a,g,p] = map (negate . fromEnum) "AGP"

  -- Example 2 from Paterson Wegmann, 1976
  -- Expected result: occurence check failed
  4 -> (nVar, IVar x1, IFunc g [IVar x1])
    where
      [x1,nVar] = [0..1]
      [g] = map (negate . fromEnum) "G"
                
  -- Jens 12.01.2020
  5 -> (nVar, IFunc f [IVar x1], IFunc f [IFunc f [IVar x1]])
    where
      [x1,nVar] = [0..1]
      [f] = map (negate . fromEnum) "F"
  -- Jens 26.02.2020
  -- do not use, function with same symbols and
  -- different number of parameters are not allowed
  6 -> (nVar, IFunc f [IVar x1, IVar x2], IFunc f [IVar x1])
    where 
      [x1,x2,nVar] = [0..2]
      [f] = map (negate . fromEnum) "F"

  _ -> error $ "assert Failed! getTestCaseI " ++ show no
  


-- ****************************************************************************
getTestCaseIN :: Int -> Int -> ITask -- (Int,Int,(ITerm, ITerm))
getTestCaseIN no n = case no of
  -- nTerm = n + 2
  0 -> (n+1,(IFunc e [(IFunc f [varx i, varx i]) | i <- [0..n-1] ]),
        (IFunc e [varx i | i <- [1..n] ]))
  -- Mueller page 39, k = 2n, edges = 4n
  1 -> (n+1, IFunc f [varx i | i <- [1..n]],
                   IFunc f [(IFunc g [varx i, varx i]) | i <- [0..n-1]])

  -- Mueller page 40, nTerm = 2n + 4, k = 3n, edges = 8n
  2 -> (n+1,
        IFunc f [(IFunc p [varx i | i <-[1..n]]),
                  (IFunc q [varx i | i <-[1..n]])],
         IFunc f [(IFunc p [(IFunc g [varx i, varx i]) | i <- [0..n-1]]),
                  (IFunc q [(IFunc g [varx i, varx i]) | i <- [0..n-1]])])
                      
  -- Mueller page 41 - not unificable due to different function symbols
  3 -> (n, IFunc f $ [varx i | i<-[1..n-1]] ++ [IFunc h []],
                 IFunc f [(IFunc g [varx i, varx i]) | i <- [0..n-1]])
                      
  -- Mueller page 42 - not unificable due to failed occurence check
  4 -> (nVar, IFunc f [IVar x, funcGN n [IVar x], IVar x],
                    IFunc f [funcGN n [IVar y], IVar y, IVar y])
   where [x,y,nVar] = [0..2]                      
  -- Mueller page 43 - not unificable due to different function symbols
  5 -> (n+1, IFunc f [varx i | i <- [1..n]],
                   IFunc h [(IFunc g [varx i, varx i]) | i <- [0..n-1]])

  -- unifiable, nTerm = 2n + 2, k = 2n, edges = 4n
  6 -> (nVar, IFunc f [funcGN n [IVar x]],
                      IFunc f [funcGN n [IVar y]])
   where [x,y,nVar] = [0..2]                      
                      
  _ -> error $ "assert Failed! getTestCaseIN " ++ show n
  where
    varx i = IVar i
    [e,f,g,h,p,q] = map (negate . fromEnum) ("EFGHPQ")
    funcGN :: Int -> [ITerm] -> ITerm
    funcGN i childs
      | i == 1 = (IFunc g childs)
      | otherwise = (IFunc g [ funcGN (i-1) childs ])
      
