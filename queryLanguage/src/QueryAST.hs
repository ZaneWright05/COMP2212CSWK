module QueryAST where


-- the operators in the query language
data Expr = Load String           -- LOAD (file.csv)
          | Union TrackedExpr TrackedExpr       -- UNION (expr) (expr)
          | Diff TrackedExpr TrackedExpr        -- DIFF (expr) (expr)
          | CartProd TrackedExpr TrackedExpr    -- CARTPROD (expr) (expr)
          | Proj [ProjVal] TrackedExpr   -- PROJ [projections] (expr)
          | Select Pred TrackedExpr      -- SELECT (pred) (expr)
          | Join Int Int TrackedExpr TrackedExpr -- JOIN col1 col2 (expr) (expr)
          | Merge TrackedExpr TrackedExpr       -- MERGE (expr) (expr)
          | Intersect TrackedExpr TrackedExpr   -- INTERSECT (expr) (expr)
          deriving (Show)

-- types for the projections in PROJ
data ProjVal = Col Int               
             | Const String
             | Condition Pred ProjVal ProjVal 
             deriving (Show)

-- types for the predicates in SELECT
data Pred = Eql String Int        -- EQL "value" col
          | Neq String Int        -- NEQ "value" col
          | EqCol Int Int         -- EQCOL col1 col2
          | NeqCol Int Int        -- NEQCOL col1 col2
          | And Pred Pred         -- AND (pred) (pred)
          | Or Pred Pred          -- OR (pred) (pred)
          | Not Pred              -- NOT (pred)
          deriving (Show)

-- store the parsed expression and its line number in the file
-- for error reporting
data TrackedExpr = TrackedExpr Expr Int
  deriving (Show)