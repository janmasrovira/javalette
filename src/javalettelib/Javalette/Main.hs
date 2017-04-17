{-# LANGUAGE RecordWildCards #-}
module Javalette.Main where

import System.Exit
import System.IO
import Javalette.Parser
import System.Environment
import Javalette.Typechecker
import Extra
import Data.Functor
import Options.Applicative

data CLIOpts = Opts {
  _srcPath :: FilePath
  }

optsInfo :: Parser CLIOpts
optsInfo = Opts
  <$> argument str (metavar "FILE")

parOpts :: ParserInfo CLIOpts
parOpts = info (optsInfo <**> helper)
      ( fullDesc
     <> progDesc "Compile a Javalette source file"
     <> header "jlc - The Javalette compiler" )

main :: IO ()
main = do
  Opts{..} <- execParser parOpts
  res <- parse <$> readFile _srcPath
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
