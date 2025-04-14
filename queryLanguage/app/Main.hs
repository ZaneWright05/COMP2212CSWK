module Main (
    main
  ) where

import QueryAST
import QueryLexer
import QueryParser
import QueryEvaluator

import System.IO
import System.Environment
import Control.Exception

main :: IO ()
main =
  catch main' noParse
  where
    noParse :: SomeException -> IO ()
    noParse e = print  ("Error: Unable to parse the query." ++ show e)

main' = do 
  print "Enter a query expression:"
  input <- getLine
  let tokens = alexScanTokens input
  print tokens
  let parsed = parse tokens
  print parsed
  QueryEvaluator.evaluate parsed