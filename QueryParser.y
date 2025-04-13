{
module QueryParser where

import QueryLexer
import QueryAST
}

%name parse
%tokentype { Token }
%error { parseError }

-- Define operator precedence
%left UNION DIFF INTERSECT
%left CARTPROD JOIN MERGE
%left PROJ SELECT

%token
  LOAD      { TLOAD $$ }
  UNION     { TUNION $$ }
  DIFF      { TDIFF $$ }
  CARTPROD  { TCARTPROD $$ }
  PROJ      { TPROJ $$ }
  SELECT    { TSELECT $$ }
  JOIN      { TJOIN $$ }
  MERGE     { TMERGE $$ }
  INTERSECT { TINTERSECT $$ }
  CONCAT    { TCONCAT $$ }
  SUBSTR    { TSUBSTR $$ }
  IF        { TIF $$ }
  THEN      { TTHEN $$ }
  ELSE      { TELSE $$ }
  
  EQL       { TEQL $$ }
  NEQ       { TNEQ $$ }
  AND       { TAND $$ }
  OR        { TOR $$ }
  NOT       { TNOT $$ }
  EQCOL     { TEQCOL $$ }
  NEQCOL    { TNEQCOL $$ }
  CONTAINS  { TCONTAINS $$ }
  LENGTH    { TLENGTH $$ }
  STARTSWITH { TSTARTSWITH $$ }
  ENDSWITH  { TENDSWITH $$ }
  
  '>'       { TGREATER $$ }
  '<'       { TLESS $$ }
  '=='      { TEQUAL $$ }
  '!='      { TNOTEQUAL $$ }
  '&&'      { TAND_OP $$ }
  '||'      { TOR_OP $$ }
  '!'       { TNOT_OP $$ }
  
  '('       { TLPAREN $$ }
  ')'       { TRPAREN $$ }
  '['       { TLBRACKET $$ }
  ']'       { TRBRACKET $$ }
  ','       { TCOMMA $$ }
  '.'       { TDOT $$ }
  
  STRING    { TSTRING $$ $$ }
  INT       { TINT $$ $$ }
  CSVFILE   { TCSVFILE $$ $$ }
  ID        { TID $$ $$ }

%%

-- Syntax rules for primary expressions
Expr : LOAD '(' CSVFILE ')'                { Load $1 $3 }
     | UNION '(' Expr ')' '(' Expr ')'     { Union $1 $3 $6 }
     | DIFF '(' Expr ')' '(' Expr ')'      { Diff $1 $3 $6 }
     | CARTPROD '(' Expr ')' '(' Expr ')'  { CartProd $1 $3 $6 }
     | PROJ '[' ProjList ']' '(' Expr ')'  { Proj $1 $3 $6 }
     | SELECT '(' Pred ')' '(' Expr ')'    { Select $1 $3 $6 }
     | JOIN INT ',' INT ',' '(' Expr ')' '(' Expr ')' { Join $1 $2 $4 $7 $10 }
     | MERGE '(' Expr ')' '(' Expr ')'     { Merge $1 $3 $6 }
     | INTERSECT '(' Expr ')' '(' Expr ')' { Intersect $1 $3 $6 }
     | '(' Expr ')'                        { $2 }

-- Projection list syntax rules
ProjList : ProjVal                         { [$1] }
         | ProjVal ',' ProjList            { $1 : $3 }

-- Projection value syntax rules
ProjVal : INT                              { Col $1 }
        | STRING                           { Const $1 }
        | CONCAT '(' ProjVal ')' '(' ProjVal ')' { Concat $1 $3 $6 }
        | SUBSTR INT ',' INT ',' '(' ProjVal ')' { Substr $1 $2 $4 $7 }
        | IF '(' Pred ')' THEN '(' ProjVal ')' ELSE '(' ProjVal ')' { IfThenElse $1 $3 $7 $11 }

-- Predicate syntax rules
Pred : EQL STRING INT                      { Eql $1 $2 $3 }
     | NEQ STRING INT                      { Neq $1 $2 $3 }
     | EQCOL INT INT                       { EqCol $1 $2 $3 }
     | NEQCOL INT INT                      { NeqCol $1 $2 $3 }
     | AND '(' Pred ')' '(' Pred ')'       { And $1 $3 $6 }
     | OR '(' Pred ')' '(' Pred ')'        { Or $1 $3 $6 }
     | NOT '(' Pred ')'                    { Not $1 $3 }
     | CONTAINS STRING INT                 { Contains $1 $2 $3 }
     | LENGTH '(' Oper ')' INT             { Length $1 $3 $5 }
     | STARTSWITH STRING INT               { StartsWith $1 $2 $3 }
     | ENDSWITH STRING INT                 { EndsWith $1 $2 $3 }

-- Operator syntax rules
Oper : '>' INT                             { Greater $1 $2 }
     | '<' INT                             { Less $1 $2 }
     | '==' INT                            { Equal $1 $2 }
     | '!=' INT                            { NotEqual $1 $2 }
     | '&&' '(' Oper ')' '(' Oper ')'      { AndOp $1 $3 $6 }
     | '||' '(' Oper ')' '(' Oper ')'      { OrOp $1 $3 $6 }
     | '!' '(' Oper ')'                    { NotOp $1 $3 }

{
-- Error handling function
parseError :: [Token] -> a
parseError [] = error "意外的输入结束"
parseError (t:_) = error $ "解析错误，位置：" ++ show (tokenPosn t)

-- Main parsing function
parseExpr :: String -> Expr
parseExpr = parse . lexer
}