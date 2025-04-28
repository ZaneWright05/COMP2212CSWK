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
        -- Added: use try to wrap readFile, catch IOException
        fileResult <- try (readFile x) :: IO (Either IOException String)
        case fileResult of
          -- Added: output error message when file reading fails
          Left _ -> putStrLn "Error: File not found or cannot be read."
          Right content -> runWithCatch (head (lines content))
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


-- Added: add a catch layer outside the run function to catch runtime exceptions
runWithCatch :: String -> IO ()
runWithCatch input = catch (run input) runtimeHandler
  where
    runtimeHandler :: SomeException -> IO ()
    runtimeHandler e = putStrLn $ "Runtime error: " ++ show e


run :: String -> IO ()
run input = do
  let tokens = alexScanTokens input
  -- print tokens
  let parsed = parse tokens
  -- print parsed
  QueryEvaluator.evaluate parsed

isFile :: String -> Bool
isFile = isSuffixOf ".cql"