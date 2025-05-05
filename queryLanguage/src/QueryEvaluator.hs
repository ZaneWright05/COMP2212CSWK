module QueryEvaluator (
    eval
  , evaluateCQL
  , prettyPrintCSV
  , wrapError
  , TrackedExpr(..)
  , CSV
  , PRED(..)
  , PROJVAL(..)
  , RunTimeError(..)
  ) where

import QueryAST
import Implementation
import Data.List (intercalate)
import Control.Exception

eval :: TrackedExpr -> IO CSV
eval (TrackedExpr (Load path) pos) = do load path `catch` \e -> throw (wrapError pos e)

eval (TrackedExpr (CartProd e1 e2) pos) = do
    csv1 <- eval e1
    csv2 <- eval e2
    evaluate (cartProd csv1 csv2) `catch` \e -> throw (wrapError pos e)

eval (TrackedExpr (Union e1 e2) pos) = do
    csv1 <- eval e1
    csv2 <- eval e2
    evaluate (csv1 `union` csv2) `catch` \e -> throw (wrapError pos e)

eval (TrackedExpr (Diff e1 e2) pos) = do
    csv1 <- eval e1
    csv2 <- eval e2
    evaluate (csv1 `diff` csv2) `catch` \e -> throw (wrapError pos e)


eval (TrackedExpr (Intersect e1 e2) pos) = do
    c1 <- eval e1
    c2 <- eval e2
    evaluate (c1 `intersect` c2) `catch` \e -> throw (wrapError pos e)

eval (TrackedExpr (Proj cols expr) pos) = do
    csv <- eval expr
    evaluate (proj (projValEval cols) csv) `catch` \e -> throw (wrapError pos e)

eval (TrackedExpr (Select predicate expr) pos) = do
    csv <- eval expr
    evaluate (select (predEval predicate) csv) `catch` \e -> throw (wrapError pos e)

eval (TrackedExpr (Join c1 c2 e1 e2) pos) = do
    csv1 <- eval e1
    csv2 <- eval e2
    evaluate (join c1 c2 csv1 csv2) `catch` \e -> throw (wrapError pos e)

eval (TrackedExpr (Merge e1 e2) pos) = do
    csv1 <- eval e1
    csv2 <- eval e2
    evaluate (merge csv1 csv2) `catch` \e -> throw (wrapError pos e)

projValEval :: [ProjVal] -> [PROJVAL]
projValEval [] = []
projValEval (Col x:xs) = COL x : projValEval xs
projValEval (Const x:xs) = CONST x : projValEval xs
projValEval (Condition predicate x y:xs) =
    case (projValEval[x], projValEval[y]) of
        ([x'], [y']) -> CONDITION (predEval predicate) x' y' : projValEval xs
        _ -> error "Invalid projection value"
projValEval _ = error "Unsupported projection value"

predEval :: Pred -> PRED
predEval (Eql x pos) = EQL x pos
predEval (Neq x pos) = NEQ x pos
predEval (EqCol x y) = EQCOL x y
predEval (NeqCol x y) = NEQCOL x y
predEval (And x y) = AND (predEval x) (predEval y)
predEval (Or x y) = OR (predEval x) (predEval y)
predEval (Not x) = NOT (predEval x)
predEval _ = error "Unsupported predicate"

evaluateCQL :: TrackedExpr -> IO String
evaluateCQL e1 = do 
    csvIO <- eval e1
    let csv = sortCSV csvIO
    return (prettyPrintCSV csv)

prettyPrintCSV :: [[String]] -> String
prettyPrintCSV = unlines . map (intercalate ",")

wrapError :: Int -> SomeException -> SomeException
wrapError pos e =
    case fromException e of
        Just (ProjectionError msg) -> throw (ProjectionError ("PROJ at char " ++ show pos ++ ": " ++ msg))
        Just (InputError msg) -> throw (InputError ("LOAD at char " ++ show pos ++ ": " ++ msg))
        Just (SelectionError msg) -> throw (SelectionError ("SELECT at char " ++ show pos ++ ": " ++ msg))
        Just (JoinError msg) -> throw (JoinError ("JOIN at char " ++ show pos ++ ": " ++ msg))
        Just (DiffError msg) -> throw (DiffError ("DIFF at char " ++ show pos ++ ": " ++ msg))
        Just (UnionError msg) -> throw (UnionError ("UNION at char " ++ show pos ++ ": " ++ msg))
        Just (IntersectError msg) -> throw (IntersectError ("INTERSECT at char " ++ show pos ++ ": " ++ msg))
        Just (UntrackedError msg) -> throw (UntrackedError ("UNTRACKED at char " ++ show pos ++ ": " ++ msg))
        Nothing -> throw (UntrackedError ("Untracked at char" ++ show pos ++ ": "  ++ displayException e))
