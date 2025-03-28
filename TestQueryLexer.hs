module TestQueryLexer where

import QueryLexer

main :: IO ()
main = do
  putStrLn "lexer test："
  testLexer "LOAD (\"A.csv\") AS A"
  testLexer "CARTPROD(A,B) AS X"
  testLexer "SELECT (EQL \"value\" 0) (LOAD (\"data.csv\"))"
  testLexer "FOREACH ( WHEN (A.1 equals A.2) DO (A.3, A.2) ) AS C"
