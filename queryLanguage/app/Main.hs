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
import Data.Bool (Bool)
import Data.List (reverse, isSuffixOf)
import Data.List.Split (endsWith)

main :: IO ()
main =
  catch main' noParse
  where
    noParse :: SomeException -> IO ()
    noParse e = print  ("Error: Unable to parse the query." ++ show e)

main' = do 
  args <- getArgs
  case args of
    [] -> do
      putStrLn "Error: No arguments provided."
      return ()
    (x:_) -> do
        if isFile x then do
          content <- readFile x
          let linesOfFile = lines content
          run (head linesOfFile)
        else do
          putStrLn "Error: Invalid argument. Please provide a .cql file."

      -- if isFile x
      --   then do
      --     content <- readFile x
      --     let linesOfFile = lines content
      --     mapM_ processLine linesOfFile
      --   else do
      --     processLine x
--   print "Enter a query expression or .cql file name:"
--   input <- getLine
--   line <- if isFile input
--     then do
--       content <- readFile input
--       return  (head (lines content))
--     else do 
--       return input
--   let tokens = alexScanTokens line
--   print tokens
--   let parsed = parse tokens
--   print parsed
--   QueryEvaluator.evaluate parsed

run :: String -> IO ()
run input = do
  let tokens = alexScanTokens input
  -- print tokens
  let parsed = parse tokens
  -- print parsed
  QueryEvaluator.evaluate parsed

isFile :: String -> Bool
isFile = isSuffixOf ".cql"