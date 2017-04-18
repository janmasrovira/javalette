{-# LANGUAGE RecordWildCards #-}
module Javalette.Main where

import Data.Functor
import Extra
import Javalette.Parser
import Javalette.Typechecker
import LLVM.General.AST         (Module)
import LLVM.General.PrettyPrint
import Options.Applicative
import Control.Monad.Extra
import System.Exit
import System.IO
import System.Process

import Javalette.CodeGenerator

data CLIOpts = Opts {
  _srcPath   :: FilePath
  , _outPath :: FilePath
  , _exePath :: Maybe FilePath
  }

optsInfo :: Parser CLIOpts
optsInfo = Opts
  <$> argument str (metavar "FILE")
  <*> strOption (
    short 'o'
    <> metavar "FILE"
    <> value "a.ll"
    <> showDefault
    <> help "Output LLVM file")
  <*> optional (strOption (
    short 'x'
    <> metavar "FILE"
    -- <> value "a.x"
    -- <> showDefault
    <> help "Output executable file"))

parOpts :: ParserInfo CLIOpts
parOpts = info (optsInfo <**> helper)
      ( fullDesc
     <> progDesc "Compile a Javalette source file"
     <> header "jlc - The Javalette compiler" )

showModule :: Module -> String
showModule = showPretty

main :: IO ()
main = do
  Opts{..} <- execParser parOpts
  res <- parse <$> readFile _srcPath
  prog <- except jvlError return res
  void $ except jvlErrorShow return (checkProgram prog)
  let llcode = showModule (codeGen prog)
  writeFile _outPath llcode
  hPutStr stderr $ unlines ["OK"]
  print (codeGen prog)
  whenJust _exePath (llvmCompile _outPath)
  exitSuccess
  where
    jvlErrorShow :: Show e => e -> IO a
    jvlErrorShow err = jvlError (show err)
    jvlError :: String -> IO a
    jvlError err = do
        hPutStr stderr $ unlines ["ERROR", err]
        exitFailure

llvmCompile :: FilePath -> FilePath -> IO ()
llvmCompile llc exec = do
  callProcess "llvm-as-3.8" [llc, "-o", "tmp.bc"]
  callProcess "llvm-link-3.8" [bc, runtimebc, "-o", linkedbc]
  callProcess "llc-3.8" [linkedbc, "-filetype=obj", "-o", obj]
  callProcess "gcc" [obj, "-o", exec]
    where
      obj = "tmp.o"
      runtimebc = "/home/jan/projects/javalette/lib/runtime.bc"
      bc = "tmp.bc"
      linkedbc = "tmpall.bc"
