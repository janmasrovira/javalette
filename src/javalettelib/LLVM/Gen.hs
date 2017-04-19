{-# LANGUAGE FlexibleContexts #-}
module LLVM.Gen where

import           Control.Monad.State
import           Data.List
import           Data.Map            (Map)
import qualified Data.Map            as Map
import           Data.Maybe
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
label = do
  cs <- get
  let Just (l, ls) = uncons (_labels cs)
  put cs {_labels = ls}
  return l

newBlockId :: MonadState CS m => m Int
newBlockId = do
  cs <- get
  let i = _nextBlockId cs
  put cs {_nextBlockId = i + 1}
  return i

startBlock :: MonadState CS m => m Label
startBlock = do
  l <- label
  i <- newBlockId
  let b = emptyBlockBuilder i
  setBlock l b
  setCurrentBlock l
  return l

setCurrentBlock :: MonadState CS m => Label -> m ()
setCurrentBlock l = modify $ \cs -> cs {_currentBlock = l}

getBlock :: MonadState CS m => Label -> m BlockBuilder
getBlock l = fromJust . Map.lookup l <$> gets _blockTable

setBlock :: MonadState CS m => Label -> BlockBuilder -> m ()
setBlock l b = modify $ \cs -> cs {_blockTable = Map.insert l b (_blockTable cs)}

closeBlock :: MonadState CS m => Label -> Terminator -> m ()
closeBlock l term = do
  undefined
