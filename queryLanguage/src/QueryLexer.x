{
module QueryLexer
where
}

%wrapper "posn"

$digit = 0-9
$alpha = [a-zA-Z]
$alphaNum = [a-zA-Z0-9]

tokens :-
  $white+                       ;   -- ignore whitespace
  
  -- operators
  LOAD                          { \p _ -> TLOAD p }
  UNION                         { \p _ -> TUNION p }
  DIFF                          { \p _ -> TDIFF p }
  CARTPROD                      { \p _ -> TCARTPROD p }
  PROJ                          { \p _ -> TPROJ p }
  SELECT                        { \p _ -> TSELECT p }

  -- built from the above operators
  JOIN                          { \p _ -> TJOIN p }
  MERGE                         { \p _ -> TMERGE p }
  INTERSECT                     { \p _ -> TINTERSECT p }

  IF                            { \p _ -> TIF p }
  THEN                          { \p _ -> TTHEN p }
  ELSE                          { \p _ -> TELSE p }
  
  -- predicates
  EQL                           { \p _ -> TEQL p }
  NEQ                           { \p _ -> TNEQ p }
  AND                           { \p _ -> TAND p }
  OR                            { \p _ -> TOR p }
  NOT                           { \p _ -> TNOT p }
  EQCOL                         { \p _ -> TEQCOL p }
  NEQCOL                        { \p _ -> TNEQCOL p }
  
  -- punctuation
  \(                            { \p _ -> TLPAREN p }
  \)                            { \p _ -> TRPAREN p }
  \[                            { \p _ -> TLBRACKET p }
  \]                            { \p _ -> TRBRACKET p }
  \,                            { \p _ -> TCOMMA p }
  
  -- strings and numbers
  -- string surrounded by single quotes
  \'[^\']*\'                   { \p s -> TSTRING p (init (drop 1 s)) }  -- remove quotes
  $digit+                       { \p s -> TINT p (read s) }
  
  -- identifiers 
  $alpha [$alphaNum \.]* \.csv  { \p s -> TCSVFILE p s }

{
-- define Token types
data Token = TLOAD AlexPosn | TUNION AlexPosn | TDIFF AlexPosn | TCARTPROD AlexPosn
           | TPROJ AlexPosn | TSELECT AlexPosn | TJOIN AlexPosn | TMERGE AlexPosn | TINTERSECT AlexPosn
           | TIF AlexPosn | TTHEN AlexPosn | TELSE AlexPosn
           | TEQL AlexPosn | TNEQ AlexPosn | TAND AlexPosn | TOR AlexPosn | TNOT AlexPosn
           | TEQCOL AlexPosn | TNEQCOL AlexPosn 
           | TLPAREN AlexPosn | TRPAREN AlexPosn | TLBRACKET AlexPosn | TRBRACKET AlexPosn
           | TCOMMA AlexPosn 
           | TSTRING AlexPosn String
           | TINT AlexPosn Int
           | TCSVFILE AlexPosn String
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
tokenPosn (TLPAREN p) = p
tokenPosn (TRPAREN p) = p
tokenPosn (TLBRACKET p) = p
tokenPosn (TRBRACKET p) = p
tokenPosn (TCOMMA p) = p
tokenPosn (TSTRING p _) = p
tokenPosn (TINT p _) = p
tokenPosn (TCSVFILE p _) = p

-- Main lexer function, using alexScanTokens to generate tokens from input strings
lexer :: String -> [Token]
lexer = alexScanTokens

-- Test functions
testLexer :: String -> IO ()
testLexer input = do
  putStrLn "Lexer output:"
  print $ lexer input
}