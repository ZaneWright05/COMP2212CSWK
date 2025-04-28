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
  LOAD      { TLOAD _ }
  UNION     { TUNION _ }
  DIFF      { TDIFF _ }
  CARTPROD  { TCARTPROD _ }
  PROJ      { TPROJ _ }
  SELECT    { TSELECT _ }
  JOIN      { TJOIN _ }
  MERGE     { TMERGE _ }
  INTERSECT { TINTERSECT _ }
  CONCAT    { TCONCAT _ }
  SUBSTR    { TSUBSTR _ }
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
  CONTAINS  { TCONTAINS _ }
--   LENGTH    { TLENGTH $$ }
  STARTSWITH { TSTARTSWITH _ }
  ENDSWITH  { TENDSWITH _ }
  
--   '>'       { TGREATER $$ }
--   '<'       { TLESS $$ }
--   '=='      { TEQUAL $$ }
--   '!='      { TNOTEQUAL $$ }
--   '&&'      { TAND_OP $$ }
--   '||'      { TOR_OP $$ }
--   '!'       { TNOT_OP $$ }
  
  '('       { TLPAREN _}
  ')'       { TRPAREN _}
  '['       { TLBRACKET _ }
  ']'       { TRBRACKET _ }
  ','       { TCOMMA _}
--   '.'       { TDOT $$ }
  
  STRING    { TSTRING _ $$ }
  INT       { TINT _ $$ }
  CSVFILE   { TCSVFILE _ $$ }
--   ID        { TID $$ $$ }

%%

-- Syntax rules for primary expressions
Expr : LOAD CSVFILE               { Load $2 }
     | UNION '(' Expr ')' '(' Expr ')'     { Union $3 $6 }
     | DIFF '(' Expr ')' '(' Expr ')'      { Diff $3 $6 }
     | CARTPROD '(' Expr ')' '(' Expr ')'  { CartProd $3 $6 }
     | PROJ '[' ProjList ']' '(' Expr ')'  { Proj $3 $6 }
     | SELECT '(' Pred ')' '(' Expr ')'    { Select $3 $6 }
     | JOIN INT INT '(' Expr ')' '(' Expr ')' { Join $2 $3 $5 $8}
     | MERGE '(' Expr ')' '(' Expr ')'     { Merge $3 $6 }
     | INTERSECT '(' Expr ')' '(' Expr ')' { Intersect $3 $6 }
     | '(' Expr ')'                        { $2 }

-- Projection list syntax rules
ProjList : ProjVal                         { [$1] }
         | ProjVal ',' ProjList            { $1 : $3 }

-- Projection value syntax rules
ProjVal : INT                              { Col $1 }
        | STRING                           { Const $1 }
        | CONCAT '(' ProjVal ')' '(' ProjVal ')' { Concat $3 $6 }
        | SUBSTR INT INT '(' ProjVal ')' { Substr $2 $3 $5}
        | IF '(' Pred ')' THEN '(' ProjVal ')' ELSE '(' ProjVal ')' { Condition $3 $7 $11 }

-- Predicate syntax rules
Pred : EQL STRING INT                      { Eql $2 $3 }
     | NEQ STRING INT                      { Neq $2 $3 }
     | EQCOL INT INT                       { EqCol $2 $3 }
     | NEQCOL INT INT                      { NeqCol $2 $3 }
     | AND '(' Pred ')' '(' Pred ')'       { And $3 $6 }
     | OR '(' Pred ')' '(' Pred ')'        { Or $3 $6 }
     | NOT '(' Pred ')'                    { Not $3 }
     | CONTAINS STRING INT                 { Contains $2 $3 }
     -- | LENGTH '(' Oper ')' INT             { Length $1 $3 $5 }
     | STARTSWITH STRING INT               { StartsWith $2 $3 }
     | ENDSWITH STRING INT                 { EndsWith $2 $3 }
     | '(' Pred ')'                        { $2 }

-- Operator syntax rules
-- Oper : '>' INT                             { Greater $1 $2 }
--      | '<' INT                             { Less $1 $2 }
--      | '==' INT                            { Equal $1 $2 }
--      | '!=' INT                            { NotEqual $1 $2 }
--      | '&&' '(' Oper ')' '(' Oper ')'      { AndOp $1 $3 $6 }
--      | '||' '(' Oper ')' '(' Oper ')'      { OrOp $1 $3 $6 }
--      | '!' '(' Oper ')'                    { NotOp $1 $3 }

{
-- Error handling function
parseError :: [Token] -> a
parseError [] = error "Unexpected end of input"
parseError tokens@(t:ts) =
  let pos = tokenPosn t
      (line, col) = case pos of
                      AlexPn _ l c -> (l, c)
                      _            -> (-1, -1)
      showToken tok = show tok
      prev = "N/A"
      curr = showToken t
      next = if null ts then "N/A" else showToken (head ts)
  in error $ "Parse error at line " ++ show line ++ ", column " ++ show col ++
             ".\nCurrent token: " ++ curr ++
             "\nPrevious token: " ++ prev ++
             "\nNext token: " ++ next

-- Main parsing function
parseExpr :: String -> Expr
parseExpr = parse . lexer
}