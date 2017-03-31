module Javalette.Main where

import System.Exit
import System.IO
import Javalette.Parser
import System.Environment

main :: IO ()
main = do
  [f] <- getArgs
  res <- parse <$> readFile f
  case res of
    Left err -> do
      hPutStr stderr $ unlines ["ERROR", err]
      exitFailure
    Right prog -> do
      hPutStr stderr $ unlines ["OK"]
      exitSuccess
