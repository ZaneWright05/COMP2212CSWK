module QueryEvaluator where
import QueryAST
import Implementation
import GHC.Enum (predError)
import Data.List (intercalate, sort)

-- data Expr = Load String           -- LOAD (file.csv)
--           | Union Expr Expr       -- UNION (expr) (expr)
--           | Diff Expr Expr        -- DIFF (expr) (expr)
--           | CartProd Expr Expr    -- CARTPROD (expr) (expr)
--           | Proj [ProjVal] Expr   -- PROJ [projections] (expr)
--           | Select Pred Expr      -- SELECT (pred) (expr)
--           | Join Int Int Expr Expr -- JOIN col1 col2 (expr) (expr)
--           | Merge Expr Expr       -- MERGE (expr) (expr)
--           | Intersect Expr Expr   -- INTERSECT (expr) (expr)
--           deriving (Show)

-- -- 投影值类型
-- data ProjVal = Col Int                     -- 列引用
--              | Const String                -- 常量字符串
--              | Concat ProjVal ProjVal -- 连接两个值
--              | Substr Int Int ProjVal -- 子字符串
--              | Condition Pred ProjVal ProjVal -- 条件表达式
--              deriving (Show)

-- -- 谓词类型
-- data Pred = Eql String Int        -- EQL "value" col
--           | Neq String Int        -- NEQ "value" col
--           | EqCol Int Int         -- EQCOL col1 col2
--           | NeqCol Int Int        -- NEQCOL col1 col2
--           | And Pred Pred         -- AND (pred) (pred)
--           | Or Pred Pred          -- OR (pred) (pred)
--           | Not Pred              -- NOT (pred)
--           | Contains String Int   -- CONTAINS "value" col
--           | Length Oper Int       -- LENGTH (oper) col
--           | StartsWith String Int -- STARTSWITH "value" col
--           | EndsWith String Int   -- ENDSWITH "value" col
--           deriving (Show)


eval :: Expr -> IO CSV
eval (Load path) = do load path

eval (CartProd e1 e2) = do
    csv1 <- eval e1
    csv2 <- eval e2
    return (cartProd csv1 csv2)

eval (Union e1 e2) = do
    csv1 <- eval e1
    csv2 <- eval e2
    return (csv1 `union` csv2)

eval (Diff e1 e2) = do
    csv1 <- eval e1
    csv2 <- eval e2
    return (csv1 `diff` csv2)

eval (Intersect e1 e2) = do
    c1 <- eval e1
    c2 <- eval e2
    return (c1 `intersect` c2)

eval (Proj cols expr) = do
    csv <- eval expr
    return (proj (projValEval cols) csv)

eval (Select pred expr) = do
    csv <- eval expr
    return (select (predEval pred) csv)

eval (Join c1 c2 e1 e2) = do
    csv1 <- eval e1
    csv2 <- eval e2
    return (join c1 c2 csv1 csv2)

eval (Merge e1 e2) = do
    csv1 <- eval e1
    csv2 <- eval e2
    return (merge csv1 csv2)

projValEval :: [ProjVal] -> [PROJVAL]
projValEval [] = []
projValEval (Col x:xs) = COL x : projValEval xs
projValEval (Const x:xs) = CONST x : projValEval xs
projValEval (Condition pred x y:xs) = CONDITION (predEval pred) (head (projValEval [x])) (head (projValEval [y])) : projValEval xs
projValEval _ = error "Unsupported projection value"
-- projValEval (Concat x y:xs) = CONCAT (projValEval [x]) (projValEval [y]) : projValEval xs
-- projValEval (Substr start end x:xs) = SUBSTR start end (projValEval [x]) : projValEval xs

predEval :: Pred -> PRED
predEval (Eql x pos) = EQL x pos
predEval (Neq x pos) = NEQ x pos
predEval (EqCol x y) = EQCOL x y
predEval (NeqCol x y) = NEQCOL x y
predEval (And x y) = AND (predEval x) (predEval y)
predEval (Or x y) = OR (predEval x) (predEval y)
predEval (Not x) = NOT (predEval x)
predEval _ = error "Unsupported predicate"
-- predEval (Contains x pos) = CONTAINS x pos
-- predEval (Length op pos) = LENGTH op pos
-- predEval (StartsWith x pos) = STARTSWITH x pos
-- predEval (EndsWith x pos) = ENDSWITH x pos


evaluate :: Expr -> IO ()
evaluate e1 = do 
    csvIO <- eval e1
    let csv = sortCSV csvIO
    putStrLn (prettyPrintCSV csv)

prettyPrintCSV :: [[String]] -> String
prettyPrintCSV = unlines . map (intercalate ", ")