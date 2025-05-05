module QueryEvaluator where
import QueryAST
import Implementation
import Debug.Trace (trace, traceIO)
import Data.List (intercalate, sort)
import Control.Exception
import GHC.IO.Exception (IOErrorType(UserError))
import Control.Exception (Exception(displayException), SomeException, throw, evaluate)
import Implementation (RunTimeError(InputError))
import GHC.Base (SPEC)
import Data.String (String)
-- import Control.Exception (SomeException(SomeException))
-- import Implementation (ProjectionError(ProjectionError))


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

eval (TrackedExpr (Select pred expr) pos) = do
    csv <- eval expr
    evaluate (select (predEval pred) csv) `catch` \e -> throw (wrapError pos e)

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
projValEval (Condition pred x y:xs) = CONDITION (predEval pred) (head (projValEval [x])) (head (projValEval [y])) : projValEval xs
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
    -- traceIO (show csvIO)
    let csv = sortCSV csvIO
    -- traceIO (show csv)
    return (prettyPrintCSV csv)

prettyPrintCSV :: [[String]] -> String
prettyPrintCSV = unlines . map (intercalate ",")

wrapError :: Int -> SomeException -> SomeException
wrapError pos e =
    case fromException e of
        Just (ProjectionError msg) -> throw (ProjectionError ("PROJ at char " ++ show pos ++ ": " ++ displayException e))
        Just (InputError msg) -> throw (InputError ("LOAD at char " ++ show pos ++ ": " ++ displayException e))
        Just (SelectionError msg) -> throw (SelectionError ("SELECT at char " ++ show pos ++ ": " ++ displayException e))
        Just (JoinError msg) -> throw (JoinError ("JOIN at char " ++ show pos ++ ": " ++ displayException e))
        Just (DiffError msg) -> throw (DiffError ("DIFF at char " ++ show pos ++ ": " ++ displayException e))
        Just (UnionError msg) -> throw (UnionError ("UNION at char " ++ show pos ++ ": " ++ displayException e))
        Just (IntersectError msg) -> throw (IntersectError ("INTERSECT at char " ++ show pos ++ ": " ++ displayException e))
        Just (UntrackedError msg) -> throw (UntrackedError ("UNTRACKED at char " ++ show pos ++ ": " ++ displayException e))
        Nothing -> throw (UntrackedError ("Untracked at char" ++ show pos ++ ": "  ++ displayException e))
