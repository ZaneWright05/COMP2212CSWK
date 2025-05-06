module Main (
    main
  ) where

import QueryLexer
import QueryParser
import QueryEvaluator

import System.IO
import System.Environment
import Control.Exception
import Data.List (isSuffixOf)
import Data.Maybe
import Prelude
import Data.String (String)

main :: IO ()
main = do 
  args <- getArgs
  case args of
    [] -> do
      putStr "[Input Error] No arguments provided."
      return ()
    (x:_) -> do
        if isFile x then do
          content <- readFile x
          let linesOfFile = lines content
          case safeHead linesOfFile of 
            Nothing -> putStr ("[Input Error] " ++ show x ++ " is empty")
            Just line -> do
              run line
        else do
          putStr ("[Input Error] Invalid argument: " ++ show x ++ " Please provide a .cql file.")

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (a:_) = Just a

run :: String -> IO ()
run input = do
  let tokens = alexScanTokens input
  -- print tokens
  let parsed = parse tokens
  evaluated <- evaluateCQL parsed `catch` errorHandler
  putStr evaluated

isFile :: String -> Bool
isFile = isSuffixOf ".cql"

errorHandler :: SomeException -> IO String
errorHandler e = do
  let errMsg = case fromException e of
          Just (ProjectionError msg) ->  "[Runtime Projection Error] " ++ msg
          Just (InputError msg) -> "[Runtime Input Error] " ++ msg
          Just (SelectionError msg) ->  "[Runtime Selection Error] " ++ msg
          Just (JoinError msg) ->  "[Runtime Join Error] " ++ msg
          Just (DiffError msg) -> "[Runtime Diff Error] " ++ msg
          Just (UnionError msg) -> "[Runtime Union Error] " ++ msg
          Just (IntersectError msg) -> "[Runtime Intersect Error] " ++ msg
          Just (UntrackedError msg) -> msg
          Nothing -> displayException e
  return errMsg  -- Return the error message as a String