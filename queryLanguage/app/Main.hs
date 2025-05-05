module Main (
    main
  ) where

import QueryLexer
import QueryParser
import QueryEvaluator
import Implementation(RunTimeError(..))

import System.IO
import System.Environment
import Control.Exception
import Data.List (isSuffixOf)
import Data.Maybe
import Prelude
-- import Prelude (putStrLn)
-- import Control.Exception (Exception(displayException))

main :: IO ()
main = do 
  args <- getArgs
  case args of
    [] -> do
      putStrLn "Error: No arguments provided."
      return ()
    (x:_) -> do
        if isFile x then do
          content <- readFile x
          let linesOfFile = lines content
          case safeHead linesOfFile of 
            Nothing -> putStrLn "Error: Empty file."
            Just line -> do
              run line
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

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (a:_) = Just a

run :: String -> IO ()
run input = do
  let tokens = alexScanTokens input
  -- print tokens
  let parsed = parse tokens
  -- print parsed
  QueryEvaluator.evaluateCQL parsed `catch` runtimeError

isFile :: String -> Bool
isFile = isSuffixOf ".cql"

-- parseError :: SomeException -> IO ()
-- parseError = undefined

-- lexerError :: SomeException -> IO ()
-- lexerError = undefined

runtimeError :: SomeException -> IO ()
runtimeError e = do
  case fromException e of
    Just (ProjectionError msg) -> putStrLn ("[Runtime Projection Error] " ++ msg)
    Just (InputError msg) -> putStrLn ("[Runtime Input Error] " ++ msg)
    Just (SelectionError msg) -> putStrLn ("[Runtime Selection Error] " ++ msg)
    Just (JoinError msg) -> putStrLn ("[Runtime Join Error] " ++ msg)
    Just (DiffError msg) -> putStrLn ("[Runtime Diff Error] " ++ msg)
    Just (UnionError msg) -> putStrLn ("[Runtime Union Error] " ++ msg)
    Just (UntrackedError msg) -> putStrLn ("[Runtime Untracked Error] " ++ msg)
    Nothing -> putStrLn ("[Runtime Error] " ++ displayException e)