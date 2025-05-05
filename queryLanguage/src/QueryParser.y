{
module QueryParser where

import QueryLexer
import QueryAST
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
ProjList : ProjVal                         { [$1] }
         | ProjVal ',' ProjList            { $1 : $3 }

-- Projection value syntax rules
ProjVal : INT                                                       { Col $1 }
        | STRING                                                    { Const $1 }
        | IF '(' Pred ')' THEN '(' ProjVal ')' ELSE '(' ProjVal ')' { Condition $3 $7 $11 }

-- Predicate syntax rules
Pred : EQL STRING INT                      { Eql $2 $3 }
     | NEQ STRING INT                      { Neq $2 $3 }
     | EQCOL INT INT                       { EqCol $2 $3 }
     | NEQCOL INT INT                      { NeqCol $2 $3 }
     | AND '(' Pred ')' '(' Pred ')'       { And $3 $6 }
     | OR '(' Pred ')' '(' Pred ')'        { Or $3 $6 }
     | NOT '(' Pred ')'                    { Not $3 }
     | '(' Pred ')'                        { $2 }


{
-- Error handling function
parseError :: [Token] -> a
parseError [] = error "Unknown error"
parseError (t:_) = error ("Parse error at " ++ show (tokenPosn t) ++ " : " ++ show t)

-- Main parsing function
parseExpr :: String -> TrackedExpr
parseExpr = parse . lexer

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
}