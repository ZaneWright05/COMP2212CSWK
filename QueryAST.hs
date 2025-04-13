module QueryAST where

import QueryLexer (AlexPosn)

-- 表达式类型
data Expr = Load AlexPosn String           -- LOAD (file.csv)
          | Union AlexPosn Expr Expr       -- UNION (expr) (expr)
          | Diff AlexPosn Expr Expr        -- DIFF (expr) (expr)
          | CartProd AlexPosn Expr Expr    -- CARTPROD (expr) (expr)
          | Proj AlexPosn [ProjVal] Expr   -- PROJ [projections] (expr)
          | Select AlexPosn Pred Expr      -- SELECT (pred) (expr)
          | Join AlexPosn Int Int Expr Expr -- JOIN col1 col2 (expr) (expr)
          | Merge AlexPosn Expr Expr       -- MERGE (expr) (expr)
          | Intersect AlexPosn Expr Expr   -- INTERSECT (expr) (expr)
          deriving (Show)

-- 投影值类型
data ProjVal = Col Int                     -- 列引用
             | Const String                -- 常量字符串
             | Concat AlexPosn ProjVal ProjVal -- 连接两个值
             | Substr AlexPosn Int Int ProjVal -- 子字符串
             | IfThenElse AlexPosn Pred ProjVal ProjVal -- 条件表达式
             deriving (Show)

-- 谓词类型
data Pred = Eql AlexPosn String Int        -- EQL "value" col
          | Neq AlexPosn String Int        -- NEQ "value" col
          | EqCol AlexPosn Int Int         -- EQCOL col1 col2
          | NeqCol AlexPosn Int Int        -- NEQCOL col1 col2
          | And AlexPosn Pred Pred         -- AND (pred) (pred)
          | Or AlexPosn Pred Pred          -- OR (pred) (pred)
          | Not AlexPosn Pred              -- NOT (pred)
          | Contains AlexPosn String Int   -- CONTAINS "value" col
          | Length AlexPosn Oper Int       -- LENGTH (oper) col
          | StartsWith AlexPosn String Int -- STARTSWITH "value" col
          | EndsWith AlexPosn String Int   -- ENDSWITH "value" col
          deriving (Show)

-- 操作符类型
data Oper = Greater AlexPosn Int           -- > int
          | Less AlexPosn Int              -- < int
          | Equal AlexPosn Int             -- == int
          | NotEqual AlexPosn Int          -- != int
          | AndOp AlexPosn Oper Oper       -- && (oper) (oper)
          | OrOp AlexPosn Oper Oper        -- || (oper) (oper)
          | NotOp AlexPosn Oper            -- !(oper)
          deriving (Show)