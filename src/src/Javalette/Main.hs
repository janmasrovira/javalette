module Javalette.Main where

import System.Exit
import System.IO
import Javalette.Parser
import System.Environment
import Javalette.Typechecker
import Extra
import Data.Functor

main :: IO ()
main = do
  [f] <- getArgs
  res <- parse <$> readFile f
  prog <- except jvlError return res
  void $ except jvlErrorShow return (checkProgram prog)
  hPutStr stderr $ unlines ["OK"]
  exitSuccess
  where
    jvlErrorShow :: Show e => e -> IO a
    jvlErrorShow err = jvlError (show err)
    jvlError :: String -> IO a
    jvlError err = do
        hPutStr stderr $ unlines ["ERROR", err]
        exitFailure
