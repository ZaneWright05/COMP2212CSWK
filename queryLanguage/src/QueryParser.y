{
module QueryParser where

import QueryLexer
import QueryAST
import Control.Exception
import Data.Char (toUpper)
}

%name parse
%tokentype { Token }
%error { parseError }

%left UNION DIFF INTERSECT
%left CARTPROD JOIN MERGE
%left PROJ SELECT

%token
  LOAD      { TLOAD _}
  UNION     { TUNION _}
  DIFF      { TDIFF _ }
  CARTPROD  { TCARTPROD _ }
  PROJ      { TPROJ _ }
  SELECT    { TSELECT _ }
  JOIN      { TJOIN _ }
  MERGE     { TMERGE _ }
  INTERSECT { TINTERSECT _ }
  IF        { TIF _ }
  THEN      { TTHEN _ }
  ELSE      { TELSE _ }
  EQL       { TEQL _ }
  NEQ       { TNEQ _ }
  AND       { TAND _ }
  OR        { TOR _ }
  NOT       { TNOT _}
  EQCOL     { TEQCOL _ }
  NEQCOL    { TNEQCOL _}
  '('       { TLPAREN _}
  ')'       { TRPAREN _}
  '['       { TLBRACKET _ }
  ']'       { TRBRACKET _ }
  ','       { TCOMMA _}
  STRING    { TSTRING _ $$ }
  INT       { TINT _ $$ }
  CSVFILE   { TCSVFILE _ $$ }

%%

-- Syntax rules for primary expressions
Expr : LOAD CSVFILE                           {TrackedExpr (Load $2) (tokenColumn $1)}
     | UNION '(' Expr ')' '(' Expr ')'        {TrackedExpr (Union $3 $6) (tokenColumn $1)}
     | DIFF '(' Expr ')' '(' Expr ')'         {TrackedExpr (Diff $3 $6)  (tokenColumn $1)}
     | CARTPROD '(' Expr ')' '(' Expr ')'     {TrackedExpr (CartProd $3 $6)  (tokenColumn $1)}
     | PROJ '[' ProjList ']' '(' Expr ')'     {TrackedExpr (Proj $3 $6) (tokenColumn $1)}
     | SELECT '(' Pred ')' '(' Expr ')'       {TrackedExpr (Select $3 $6)  (tokenColumn $1)}
     | JOIN INT INT '(' Expr ')' '(' Expr ')' {TrackedExpr (Join $2 $3 $5 $8)  (tokenColumn $1)}
     | MERGE '(' Expr ')' '(' Expr ')'        {TrackedExpr (Merge $3 $6)  (tokenColumn $1)}
     | INTERSECT '(' Expr ')' '(' Expr ')'    {TrackedExpr (Intersect $3 $6)  (tokenColumn $1)}
     | '(' Expr ')'                           {$2}

-- Projection list syntax rules
ProjList :                             { [] }
     | ProjVal                         { [$1] }
     | ProjVal ',' ProjList            { $1 : $3 }

-- Projection value syntax rules
ProjVal : INT                                                    { Col $1 }
     | STRING                                                    { Const $1 }
     | IF '(' Pred ')' THEN '(' ProjVal ')' ELSE '(' ProjVal ')' { Condition $3 $7 $11 }
     | IF '('Pred')' ELSE '(' ProjVal ')'                        { errorWithoutStackTrace ("[Parser Error] IF statement missing a THEN clause at char " ++ show (tokenColumn $1))}
     | IF '('Pred')' THEN '(' ProjVal ')'                        { errorWithoutStackTrace ("[Parser Error] IF statement missing an ELSE clause at char " ++ show (tokenColumn $1))}
     | IF THEN '(' ProjVal ')' ELSE '(' ProjVal ')'              { errorWithoutStackTrace ("[Parser Error] IF statement missing a condition at char " ++ show (tokenColumn $1))}
     | IF '(' Pred ')' THEN ELSE '(' ProjVal ')'                 { errorWithoutStackTrace ("[Parser Error] IF statement missing a THEN clause at char " ++ show (tokenColumn $1))}
     | IF '(' Pred ')' THEN '(' ProjVal ')' ELSE                 { errorWithoutStackTrace ("[Parser Error] IF statement missing an ELSE clause at char " ++ show (tokenColumn $1))}

-- Predicate syntax rules
Pred : EQL STRING INT                      { Eql $2 $3 }
     | EQL INT STRING                      { errorWithoutStackTrace ("[Parser Error] EQL at char "++ show (tokenColumn $1) ++" should be used with STRING INT ")}
     | EQL INT INT                         { errorWithoutStackTrace ("[Parser Error] EQL at char "++ show (tokenColumn $1) ++" should be used with STRING INT ")}
     | EQL STRING STRING                   { errorWithoutStackTrace ("[Parser Error] EQL at char "++ show (tokenColumn $1) ++" should be used with STRING INT ")}
     
     | NEQ STRING INT                      { Neq $2 $3 }
     | NEQ INT STRING                      { errorWithoutStackTrace ("[Parser Error] NEQ at char "++ show (tokenColumn $1) ++" should be used with STRING INT ")}
     | NEQ INT INT                         { errorWithoutStackTrace ("[Parser Error] NEQ at char "++ show (tokenColumn $1) ++" should be used with STRING INT ")}
     | NEQ STRING STRING                   { errorWithoutStackTrace ("[Parser Error] NEQ at char "++ show (tokenColumn $1) ++" should be used with STRING INT ")}
     
     | EQCOL INT INT                       { EqCol $2 $3 }
     | EQCOL INT STRING                    { errorWithoutStackTrace ("[Parser Error] EQCOL at char "++ show (tokenColumn $1) ++" should be used with INT INT ")}
     | EQCOL STRING INT                    { errorWithoutStackTrace ("[Parser Error] EQCOL at char "++ show (tokenColumn $1) ++" should be used with INT INT ")}
     | EQCOL STRING STRING                 { errorWithoutStackTrace ("[Parser Error] EQCOL at char "++ show (tokenColumn $1) ++" should be used with INT INT ")}

     | NEQCOL INT INT                      { NeqCol $2 $3 }
     | NEQCOL INT STRING                   { errorWithoutStackTrace ("[Parser Error] NEQCOL at char "++ show (tokenColumn $1) ++" should be used with INT INT ")}
     | NEQCOL STRING INT                   { errorWithoutStackTrace ("[Parser Error] NEQCOL at char "++ show (tokenColumn $1) ++" should be used with INT INT ")}
     | NEQCOL STRING STRING                { errorWithoutStackTrace ("[Parser Error] NEQCOL at char "++ show (tokenColumn $1) ++" should be used with INT INT ")}

     | AND '(' Pred ')' '(' Pred ')'       { And $3 $6 }
     | AND '(' Pred ')'                    { errorWithoutStackTrace ("[Parser Error] AND at char "++ show (tokenColumn $1) ++" needs two predicates ")}
     
     | OR '(' Pred ')' '(' Pred ')'        { Or $3 $6 }
     | OR '(' Pred ')'                     { errorWithoutStackTrace ("[Parser Error] OR at char "++ show (tokenColumn $1) ++" needs two predicates ")}
     
     | NOT '(' Pred ')'                    { Not $3 }
     | NOT                                 {errorWithoutStackTrace ("[Parser Error] NOT at char "++ show (tokenColumn $1) ++" needs a predicate ")}
     | '(' Pred ')'                        { $2 }



{
parseError :: [Token] -> a
parseError [] = error "[Lexer Error] Empty token list."
parseError (a@(TERROR _ "\""):(TCSVFILE _ _):(TERROR _ "\""):_) =  errorWithoutStackTrace
     ("[Lexer Error] Double quotes surrounding the CSV file name at char " ++ show (tokenColumn a) ++ " please remove them.")
-- lexical cases, wrong/unclosed quotes or unrecognised tokens 
parseError (a@(TERROR _ "\""):_) =  errorWithoutStackTrace 
     ("[Lexer Error] Double quotes used at char " ++ show (tokenColumn a) ++ ", if surrounding a string constant please replace with single quotes (')." )
parseError (a@(TERROR _ "\'"):(TERROR _ _):_) = errorWithoutStackTrace
     ("[Lexer Error] Single quote used at char " ++ show (tokenColumn a) ++ ", please ensure it is closed with another single quote (').")
parseError (a@(TERROR _ str):_) = errorWithoutStackTrace
     ("[Lexer Error] Unrecognised token " ++ str ++ " at char " ++ show (tokenColumn a) ++ ", maybe you meant " ++ (lDistance (map toUpper str) ("",9999) keywords) ++ "?")

-- parsing cases, unclosed parenthesis/brackets
parseError (a@(TLPAREN _):_) = errorWithoutStackTrace
     ("[Parser Error] Unclosed/unexpected left parenthesis at char " ++ show (tokenColumn a))
parseError (a@(TRPAREN _):_) = errorWithoutStackTrace
     ("[Parser Error] Unclosed/unexpected right parenthesis at char " ++ show (tokenColumn a))
parseError (a@(TLBRACKET _):_) = errorWithoutStackTrace
     ("[Parser Error] Unclosed/unexpected left bracket at char " ++ show (tokenColumn a))
parseError (a@(TRBRACKET _):_) = errorWithoutStackTrace
     ("[Parser Error] Unclosed/unexpected right bracket at char " ++ show (tokenColumn a))

-- general cases, unexpected tokens or syntax errors
parseError (t:_) = errorWithoutStackTrace
     (("[Syntax Error] Unexpected token at char " ++ show (tokenColumn t) ++ ", please check your syntax."))


lDistance :: String -> (String,Int) -> [String] -> String
lDistance str (cur,x) [] = cur -- all keywords have been checked
lDistance str (cur,x) (y:ys) | distance < x = lDistance str (y,distance) ys
                              | otherwise = lDistance str (cur,x) ys 
     where distance = levenstein str y

keywords :: [String]
keywords = ["LOAD", "UNION", "DIFF", "CARTPROD", "PROJ", "SELECT", "JOIN", "MERGE", "INTERSECT",
            "IF", "THEN", "ELSE", "EQL", "NEQ", "AND", "OR", "NOT",
            "EQCOL", "NEQCOL"]

levenstein:: String -> String -> Int
levenstein x y = recursiveLevenstein x y (length x) (length y)

recursiveLevenstein :: String -> String -> Int -> Int -> Int
recursiveLevenstein _ _ n 0 = n
recursiveLevenstein _ _ 0 m = m
recursiveLevenstein x y n m | x !! (n-1) == y !! (m-1) = recursiveLevenstein x y (n-1) (m-1)
                            | otherwise = 1 + minimum [recursiveLevenstein x y n (m-1), recursiveLevenstein x y (n-1) m, recursiveLevenstein x y (n-1) (m-1)]    

tokenColumn :: Token -> Int
tokenColumn (TLOAD (AlexPn _ _ x)) = x
tokenColumn (TUNION (AlexPn _ _ x)) = x
tokenColumn (TDIFF (AlexPn _ _ x)) = x
tokenColumn (TCARTPROD (AlexPn _ _ x)) = x
tokenColumn (TPROJ (AlexPn _ _ x)) = x
tokenColumn (TSELECT (AlexPn _ _ x)) = x
tokenColumn (TJOIN (AlexPn _ _ x)) = x
tokenColumn (TMERGE (AlexPn _ _ x)) = x
tokenColumn (TINTERSECT (AlexPn _ _ x)) = x
tokenColumn (TLPAREN (AlexPn _ _ x)) = x
tokenColumn (TRPAREN (AlexPn _ _ x)) = x
tokenColumn (TERROR (AlexPn _ _ x) _) = x
tokenColumn (TCSVFILE (AlexPn _ _ x) _) = x
tokenColumn (TSTRING (AlexPn _ _ x) _) = x
tokenColumn (TINT (AlexPn _ _ x) _) = x
tokenColumn (TIF (AlexPn _ _ x)) = x
tokenColumn (TTHEN (AlexPn _ _ x)) = x
tokenColumn (TELSE (AlexPn _ _ x)) = x
tokenColumn (TEQL (AlexPn _ _ x)) = x
tokenColumn (TNEQ (AlexPn _ _ x)) = x
tokenColumn (TNEQCOL (AlexPn _ _ x)) = x
tokenColumn (TEQCOL (AlexPn _ _ x)) = x
tokenColumn (TAND (AlexPn _ _ x)) = x
tokenColumn (TOR (AlexPn _ _ x)) = x
tokenColumn (TNOT (AlexPn _ _ x)) = x
tokenColumn (TCOMMA (AlexPn _ _ x)) = x
tokenColumn (TLBRACKET (AlexPn _ _ x)) = x
tokenColumn (TRBRACKET (AlexPn _ _ x)) = x
}