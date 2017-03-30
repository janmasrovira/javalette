module Javalette.Main where

import System.Exit
import System.IO

main :: IO ()
main = do
  hPutStr stderr "ERROR"
  exitFailure
