{-# LANGUAGE FlexibleContexts #-}
module LLVM.Gen where

import           Control.Monad.State
import           Data.Map            (Map)
import qualified Data.Map            as Map
import           Extra
import           LLVM.IR

data BlockBuilder = BlockBuilder {
  _id             :: Int
  , _instructions :: [Instruction]
  , _terminator   :: Maybe Terminator
  }

data CS = CS {
  _labels         :: [Label]
  , _blockTable   :: Map Label BlockBuilder
  , _currentBlock :: Label
  , _nextBlockId  :: Int
  , _varTable     :: [Map String Value]
  }

data GlobalEnv = GEnv {
  _funTable :: Map String (Type, [Type])
  }

emptyBlockBuilder :: Int -> BlockBuilder
emptyBlockBuilder idb = BlockBuilder idb [] Nothing

iniState :: CS
iniState = CS {
  _labels = enumWords ['a'..'z']
  , _blockTable = Map.singleton entryLabel (BlockBuilder 0 [] Nothing)
  , _currentBlock = entryLabel
  , _nextBlockId = 1
  , _varTable = [mempty]
  }
  where
    entryLabel = "entry"

label :: MonadState CS m => m Label
label = undefined
