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
import QueryEvaluator (eval)
import Data.String (String)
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

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (a:_) = Just a

run :: String -> IO ()
run input = do
  let tokens = alexScanTokens input
  -- print tokens
  let parsed = parse tokens
  -- print parsed
  evaluated <- evaluateCQL parsed `catch` runtimeError
  putStr evaluated

isFile :: String -> Bool
isFile = isSuffixOf ".cql"

-- parseError :: SomeException -> IO ()
-- parseError = undefined

-- lexerError :: SomeException -> IO ()
-- lexerError = undefined

runtimeError :: SomeException -> IO String
runtimeError e = do
  let errMsg = case fromException e of
          Just (ProjectionError msg) ->  "[Runtime Projection Error] " ++ msg
          Just (InputError msg) -> "[Runtime Input Error] " ++ msg
          Just (SelectionError msg) ->  "[Runtime Selection Error] " ++ msg
          Just (JoinError msg) ->  "[Runtime Join Error] " ++ msg
          Just (DiffError msg) -> "[Runtime Diff Error] " ++ msg
          Just (UnionError msg) -> "[Runtime Union Error] " ++ msg
          Just (UntrackedError msg) -> "[Runtime Untracked Error] " ++ msg
          Just (IntersectError msg) -> "[Runtime Intersect Error] " ++ msg
          Nothing -> "[Runtime Error] " ++ displayException e
  return errMsg  -- Return the error message as a String