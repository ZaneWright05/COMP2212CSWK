module QueryAST where

import QueryLexer

-- 表达式类型
data Expr = Load String           -- LOAD (file.csv)
          | Union Expr Expr       -- UNION (expr) (expr)
          | Diff Expr Expr        -- DIFF (expr) (expr)
          | CartProd Expr Expr    -- CARTPROD (expr) (expr)
          | Proj [ProjVal] Expr   -- PROJ [projections] (expr)
          | Select Pred Expr      -- SELECT (pred) (expr)
          | Join Int Int Expr Expr -- JOIN col1 col2 (expr) (expr)
          | Merge Expr Expr       -- MERGE (expr) (expr)
          | Intersect Expr Expr   -- INTERSECT (expr) (expr)
          deriving (Show)

-- 投影值类型
data ProjVal = Col Int                     -- 列引用
             | Const String                -- 常量字符串
             | Concat ProjVal ProjVal -- 连接两个值
             | Substr Int Int ProjVal -- 子字符串
             | IfThenElse Pred ProjVal ProjVal -- 条件表达式
             deriving (Show)

-- 谓词类型
data Pred = Eql String Int        -- EQL "value" col
          | Neq String Int        -- NEQ "value" col
          | EqCol Int Int         -- EQCOL col1 col2
          | NeqCol Int Int        -- NEQCOL col1 col2
          | And Pred Pred         -- AND (pred) (pred)
          | Or Pred Pred          -- OR (pred) (pred)
          | Not Pred              -- NOT (pred)
          | Contains String Int   -- CONTAINS "value" col
          | Length Oper Int       -- LENGTH (oper) col
          | StartsWith String Int -- STARTSWITH "value" col
          | EndsWith String Int   -- ENDSWITH "value" col
          deriving (Show)

-- 操作符类型
data Oper = Greater Int           -- > int
          | Less Int              -- < int
          | Equal Int             -- == int
          | NotEqual Int          -- != int
          | AndOp Oper Oper       -- && (oper) (oper)
          | OrOp Oper Oper        -- || (oper) (oper)
          | NotOp Oper            -- !(oper)
          deriving (Show)