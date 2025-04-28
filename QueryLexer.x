{
module QueryLexer where
}

%wrapper "posn"

$digit = 0-9
$alpha = [a-zA-Z]
$alphaNum = [a-zA-Z0-9]

tokens :-
  $white+                       ;   -- ignore whitespace
  "--".*                        ;   -- ignore comments
  
  -- operators
  LOAD                          { \p s -> TLOAD p }
  UNION                         { \p s -> TUNION p }
  DIFF                          { \p s -> TDIFF p }
  CARTPROD                      { \p s -> TCARTPROD p }
  PROJ                          { \p s -> TPROJ p }
  SELECT                        { \p s -> TSELECT p }

  -- built from the above operators
  JOIN                          { \p s -> TJOIN p }
  MERGE                         { \p s -> TMERGE p }
  INTERSECT                     { \p s -> TINTERSECT p }

  IF                            { \p s -> TIF p }
  THEN                          { \p s -> TTHEN p }
  ELSE                          { \p s -> TELSE p }
  CONCAT                        { \p s -> TCONCAT p }
  SUBSTR                        { \p s -> TSUBSTR p }
  
  -- predicates
  EQL                           { \p s -> TEQL p }
  NEQ                           { \p s -> TNEQ p }
  AND                           { \p s -> TAND p }
  OR                            { \p s -> TOR p }
  NOT                           { \p s -> TNOT p }
  EQCOL                         { \p s -> TEQCOL p }
  NEQCOL                        { \p s -> TNEQCOL p }
  CONTAINS                      { \p s -> TCONTAINS p }
  -- LENGTH                        { \p s -> TLENGTH p }
  STARTSWITH                    { \p s -> TSTARTSWITH p }
  ENDSWITH                      { \p s -> TENDSWITH p }
  
  -- operators
  -- only used in the extension for the length predicate so far
  -- \>                            { \p s -> TGREATER p }
  -- \<                            { \p s -> TLESS p }
  -- "=="                          { \p s -> TEQUAL p }
  -- "!="                          { \p s -> TNOTEQUAL p }
  -- "&&"                          { \p s -> TAND_OP p }
  -- "||"                          { \p s -> TOR_OP p }
  -- \!                            { \p s -> TNOT_OP p }
  
  -- punctuation
  \(                            { \p s -> TLPAREN p }
  \)                            { \p s -> TRPAREN p }
  \[                            { \p s -> TLBRACKET p }
  \]                            { \p s -> TRBRACKET p }
  \,                            { \p s -> TCOMMA p }
  -- \.                            { \p s -> TDOT p }
  
  -- strings and numbers
  -- string surrounded by single quotes
  \'[^\']*\'                   { \p s -> TSTRING p (init (tail s)) }  -- remove quotes
  $digit+                       { \p s -> TINT p (read s) }
  
  -- identifiers 
  $alpha [$alphaNum \.]* \.csv  { \p s -> TCSVFILE p s }
  -- $alpha [$alphaNum \.]*        { \p s -> TID p s }
  . { \p s -> let (AlexPn _ l c) = p in error ("Lexical error at line " ++ show l ++ ", column " ++ show c ++ ": unexpected character '" ++ s ++ "'") }

{
-- define Token types
data Token = TLOAD AlexPosn | TUNION AlexPosn | TDIFF AlexPosn | TCARTPROD AlexPosn
           | TPROJ AlexPosn | TSELECT AlexPosn | TJOIN AlexPosn | TMERGE AlexPosn | TINTERSECT AlexPosn
           | TCONCAT AlexPosn | TSUBSTR AlexPosn
           | TIF AlexPosn | TTHEN AlexPosn | TELSE AlexPosn
           | TEQL AlexPosn | TNEQ AlexPosn | TAND AlexPosn | TOR AlexPosn | TNOT AlexPosn
           | TEQCOL AlexPosn | TNEQCOL AlexPosn 
           | TCONTAINS AlexPosn
            -- | TLENGTH AlexPosn
           | TSTARTSWITH AlexPosn | TENDSWITH AlexPosn
          --  | TGREATER AlexPosn | TLESS AlexPosn | TEQUAL AlexPosn | TNOTEQUAL AlexPosn
          --  | TAND_OP AlexPosn | TOR_OP AlexPosn | TNOT_OP AlexPosn
           | TLPAREN AlexPosn | TRPAREN AlexPosn | TLBRACKET AlexPosn | TRBRACKET AlexPosn
           | TCOMMA AlexPosn 
          --  | TDOT AlexPosn
           | TSTRING AlexPosn String
           | TINT AlexPosn Int
           | TCSVFILE AlexPosn String
          --  | TID AlexPosn String
          --  | TEOF
           deriving (Eq, Show)

-- help function to have token position
tokenPosn :: Token -> AlexPosn
tokenPosn (TLOAD p) = p
tokenPosn (TUNION p) = p
tokenPosn (TDIFF p) = p
tokenPosn (TCARTPROD p) = p
tokenPosn (TPROJ p) = p
tokenPosn (TSELECT p) = p
tokenPosn (TJOIN p) = p
tokenPosn (TMERGE p) = p
tokenPosn (TINTERSECT p) = p
tokenPosn (TCONCAT p) = p
tokenPosn (TSUBSTR p) = p
tokenPosn (TIF p) = p
tokenPosn (TTHEN p) = p
tokenPosn (TELSE p) = p
tokenPosn (TEQL p) = p
tokenPosn (TNEQ p) = p
tokenPosn (TAND p) = p
tokenPosn (TOR p) = p
tokenPosn (TNOT p) = p
tokenPosn (TEQCOL p) = p
tokenPosn (TNEQCOL p) = p
tokenPosn (TCONTAINS p) = p
-- tokenPosn (TLENGTH p) = p
tokenPosn (TSTARTSWITH p) = p
tokenPosn (TENDSWITH p) = p
-- tokenPosn (TGREATER p) = p
-- tokenPosn (TLESS p) = p
-- tokenPosn (TEQUAL p) = p
-- tokenPosn (TNOTEQUAL p) = p
-- tokenPosn (TAND_OP p) = p
-- tokenPosn (TOR_OP p) = p
-- tokenPosn (TNOT_OP p) = p
tokenPosn (TLPAREN p) = p
tokenPosn (TRPAREN p) = p
tokenPosn (TLBRACKET p) = p
tokenPosn (TRBRACKET p) = p
tokenPosn (TCOMMA p) = p
-- tokenPosn (TDOT p) = p
tokenPosn (TSTRING p _) = p
tokenPosn (TINT p _) = p
tokenPosn (TCSVFILE p _) = p
-- tokenPosn (TID p _) = p
-- tokenPosn TEOF = error "EOF has no position"

-- Main lexer function, using alexScanTokens to generate tokens from input strings
lexer :: String -> [Token]
lexer = alexScanTokens


-- Test functions
testLexer :: String -> IO ()
testLexer input = do
  putStrLn "Lexer output:"
  print $ lexer input
}