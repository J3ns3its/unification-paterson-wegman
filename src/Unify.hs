-- ########################################################################
-- Unifikation auf Termen

module Unify where
import Data.List
import Data.Char
import TestCases

-- unify erwartet eine Liste von Gleichungen und liefert entweder
--   - Nothing (wenn keine Unifikation m"oglich)
--   - Just subst, wobei subst ein MGU ist

unify :: [(STerm, STerm)] -> Maybe [(String, STerm)]
unify [] = Just []
unify (((Fun a argsA),(Fun b argsB)):xs) 
 | a == b    = unify $ (zip argsA argsB) ++ xs 
 | otherwise = Nothing

unify ((Var v,Var v'):xs) 
 | v == v' = unify xs
unify ((Var v,t):xs) 
 | v `occursInNonVar` t = Nothing
 | otherwise            = case unify (map (\(l,r) -> (subst v t l, subst v t r)) xs) of 
                            Just  ys -> Just ((v,apply ys t):ys)
                            _        -> Nothing

unify ((t,Var v):xs)  = unify ((Var v,t):xs)

-- Hilfsfunktionen f"ur die Unifikation
-- OccursCheck
occursInNonVar  v (Var _) = False
occursInNonVar  v t       = v `elem` (varsOf t)

varsOf (Var v) = [v]
varsOf (Fun f args) = concatMap varsOf args

-- Substitution auf Term anwenden
apply :: [(String, STerm)] -> STerm -> STerm
apply []         t2 = t2
apply ((v,t):xs) t2 = apply xs (subst v t t2)

subst v t (Var v')
 | v == v'       = t
 | otherwise     = Var v'
subst v t (Fun f args) = Fun f (map (subst v t) args)

