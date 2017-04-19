{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RecordWildCards  #-}
module LLVM.Gen (
  label
  , startBlock
  , closeCurrentBlock
  ) where

import           Control.Monad.State
import           Data.List
import           Data.Map            (Map)
import qualified Data.Map            as Map
import           Data.Maybe
import           Extra
import           LLVM.IR

data BlockBuilder = BlockBuilder {
  _id             :: Int
  , _instructions :: [Assigned Instruction]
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

entryLabel :: Label
entryLabel = "entry"

label :: MonadState CS m => m Label
label = do
  cs <- get
  let Just (l, ls) = uncons (_labels cs)
  put cs {_labels = ls}
  return l

label' :: MonadState CS m => String -> m Label
label' str = ((str ++ "_") ++) <$> label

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
  setBlock b l
  setCurrentBlock l
  return l

setCurrentBlock :: MonadState CS m => Label -> m ()
setCurrentBlock l = modify $ \cs -> cs {_currentBlock = l}

getBlock :: MonadState CS m => Label -> m BlockBuilder
getBlock l = fromJust . Map.lookup l <$> gets _blockTable

setBlock :: MonadState CS m => BlockBuilder -> Label -> m ()
setBlock b l = modify $ \cs -> cs {_blockTable = Map.insert l b (_blockTable cs)}

modifyBlock :: MonadState CS m => (BlockBuilder -> BlockBuilder) -> Label -> m ()
modifyBlock f l = modify $ \cs -> cs {_blockTable = Map.adjust f l (_blockTable cs)}

withCurrent :: MonadState CS m => (Label -> m a) -> m a
withCurrent = (gets _currentBlock >>=)

closeBlock :: MonadState CS m => Terminator -> Label -> m ()
closeBlock term l = do
  b <- getBlock l
  let b'
        | Just _ <- _terminator b = error "already closed"
        | otherwise = b {_terminator = Just term}
  setBlock b' l

buildBlock :: (Label, BlockBuilder) -> BasicBlock
buildBlock (l, BlockBuilder{..})
  | [] <- _instructions = error "no instructions"
  | Nothing <- _terminator = error "not closed"
  | Just t <- _terminator = BasicBlock l (reverse _instructions) t

closeCurrentBlock :: MonadState CS m => Terminator -> m ()
closeCurrentBlock = withCurrent . closeBlock

emit :: MonadState CS m => Assigned Instruction -> m ()
emit i = withCurrent (modifyBlock (appendInstr i))
  where
    appendInstr i (BlockBuilder ix is t) = BlockBuilder ix (i:is) t

inttype :: Type
inttype = IntegerType 64

add :: MonadState CS m => Value -> Value -> m Value
add a b = res (Add inttype a b)

sub :: MonadState CS m => Value -> Value -> m Value
sub a b = res (Sub inttype a b)

mul :: MonadState CS m => Value -> Value -> m Value
mul a b = res (Mul inttype a b)

newLocal :: MonadState CS m => m Value
newLocal = NVar <$> label

res :: MonadState CS m => Instruction -> m Value
res i = do
  r <- newLocal
  let a = r := i
  emit a
  return r
