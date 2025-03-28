{
module QueryLexer where
}

%wrapper "basic"

$digit = 0-9
$alpha = [a-zA-Z]
$alphaNum = [a-zA-Z0-9]

tokens :-
  $white+                       ;   -- ignore whitespace
  "--".*                        ;   -- ignore comments
  
  -- key words
  LOAD                          { \_ -> TLOAD }
  UNION                         { \_ -> TUNION }
  DIFF                          { \_ -> TDIFF }
  CARTPROD                      { \_ -> TCARTPROD }
  PROJ                          { \_ -> TPROJ }
  SELECT                        { \_ -> TSELECT }
  JOIN                          { \_ -> TJOIN }
  MERGE                         { \_ -> TMERGE }
  INTERSECT                     { \_ -> TINTERSECT }
  AS                            { \_ -> TAS }
  OUTPUT                        { \_ -> TOUTPUT }
  FOREACH                       { \_ -> TFOREACH }
  WHEN                          { \_ -> TWHEN }
  DO                            { \_ -> TDO }
  IF                            { \_ -> TIF }
  THEN                          { \_ -> TTHEN }
  ELSE                          { \_ -> TELSE }
  
  -- predicates
  EQL                           { \_ -> TEQL }
  NEQ                           { \_ -> TNEQ }
  AND                           { \_ -> TAND }
  OR                            { \_ -> TOR }
  NOT                           { \_ -> TNOT }
  EQCOL                         { \_ -> TEQCOL }
  NEQCOL                        { \_ -> TNEQCOL }
  CONTAINS                      { \_ -> TCONTAINS }
  LENGTH                        { \_ -> TLENGTH }
  STARTSWITH                    { \_ -> TSTARTSWITH }
  ENDSWITH                      { \_ -> TENDSWITH }
  equals                        { \_ -> TEQUALS }
  
  -- punctuations
  \(                            { \_ -> TLPAREN }
  \)                            { \_ -> TRPAREN }
  \[                            { \_ -> TLBRACKET }
  \]                            { \_ -> TRBRACKET }
  \,                            { \_ -> TCOMMA }
  \.                            { \_ -> TDOT }
  
  -- strings and numbers
  \"[^\"]*\"                    { \s -> TSTRING (init (tail s)) }  -- remove quates
  $digit+                       { \s -> TINT (read s) }
  
  -- identifiers 
  $alpha [$alphaNum \.]* \.csv  { \s -> TCSVFILE s }
  $alpha [$alphaNum \.]*        { \s -> TID s }

{
-- define Token types
data Token = TLOAD | TUNION | TDIFF | TCARTPROD
           | TPROJ | TSELECT | TJOIN | TMERGE | TINTERSECT
           | TAS | TOUTPUT | TFOREACH | TWHEN | TDO
           | TIF | TTHEN | TELSE
           | TEQL | TNEQ | TAND | TOR | TNOT
           | TEQCOL | TNEQCOL | TCONTAINS | TLENGTH
           | TSTARTSWITH | TENDSWITH | TEQUALS
           | TLPAREN | TRPAREN | TLBRACKET | TRBRACKET
           | TCOMMA | TDOT
           | TSTRING String
           | TINT Int
           | TCSVFILE String
           | TID String
           | TEOF
           deriving (Eq, Show)

-- Main lexer function, using alexScanTokens to generate tokens from input strings
lexer :: String -> [Token]
lexer = alexScanTokens

-- Test funcitons
testLexer :: String -> IO ()
testLexer input = do
  putStrLn "Lexer output:"
  print $ lexer input
}