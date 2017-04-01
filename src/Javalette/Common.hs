module Javalette.Common where

import Javalette.Grammar.AbsJavalette

isMain :: Ident -> Bool
isMain (Ident "main") = True
isMain _              = False
