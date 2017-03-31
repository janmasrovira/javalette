module Javalette.Parser (
  parse
  , module Javalette.Grammar.AbsJavalette
  ) where

import Javalette.Grammar.AbsJavalette
import Javalette.Grammar.ErrM
import Javalette.Grammar.LexJavalette
import Javalette.Grammar.ParJavalette

parse :: String -> Either String Prog
parse str = case pProg (myLexer str) of
  Bad e -> Left e
  Ok r  -> Right r
