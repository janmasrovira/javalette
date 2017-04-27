{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns   #-}
{-# LANGUAGE RecordWildCards  #-}
{-# LANGUAGE TupleSections    #-}
module LLVM.Gen (
  -- * Monads
  execCS
  , runCS
  , CS
  , GlobalEnv
  , mkGEnv
  , execLS
  -- * Top definitions
  , declare
  , define
  , internalGlobalConstant
  , lookupFun
  , lookupRetType
  , defineStrings
  -- * Types
  , voidType
  , int64Type
  , doubleType
  , charType
  , bytePointerType
  , stringType
  , boolType
  , arrayOfType
  , arrayOfBaseType
  , isPointer
  -- * Blocks
  , startBlock
  , closeCurrentBlock
  , getCurrentLabel
  -- * Variables
  , lookupVar
  , withScope
  , declareVar
  , bindArg
  , storeToVar
  , loadVar
  -- * Arrays
  , allocateArray
  , loadArrayElem
  , loadArrayLen
  , storeArrayElem
  -- * Call
  , call
  , callVoid
  , ret
  , retVoid
  -- * Arithmetic and logic
  , add
  , fadd
  , sub
  , fsub
  , mul
  , fmul
  , sdiv
  , fdiv
  , srem
  , land
  , lor
  , lxor
  -- * Relations and branches
  , label
  , label'
  , icmp
  , fcmp
  , br
  , brCond
  -- * Others
  , select
  , phi
  , unreachable
  , getStringPtr
  , getelementptr
  , getelementptrix
  , bitcast
  , internalVar
  -- * Debug
  , verbatim
  ) where

import           Control.Monad.Reader
import           Control.Monad.State
import           Control.Monad.Writer
import           Data.Bifunctor
import           Data.List
import           Data.Map             (Map)
import qualified Data.Map             as Map
import           Data.Maybe
import           Extra
import           LLVM.IR


data BlockBuilder = BlockBuilder {
  _id             :: Int
  , _instructions :: [Assigned Instruction]
  , _terminator   :: Maybe Terminator
  }
  deriving (Show)

data CS = CS {
  _labels              :: [Label]
  , _blockTable        :: Map Label BlockBuilder
  , _currentBlockLabel :: Label
  , _nextBlockId       :: Int
  , _varTable          :: [Map String (Type, Value)]
  }

data GlobalEnv = GEnv {
  _funTable   :: Map String (Type, [Type])
  , _strTable :: Map String (Type, Value)
  }

mkGEnv :: Map String (Type, [Type]) -> Map String (Type, Value) -> GlobalEnv
mkGEnv = GEnv

lookupFun :: MonadReader GlobalEnv m => String -> m (Type, [Type])
lookupFun fun = do
  r <- Map.lookup fun <$> asks _funTable
  return $ fromMaybe (error ("function " ++ fun ++ " not defined")) r

lookupRetType :: MonadReader GlobalEnv  m => String -> m Type
lookupRetType fun = fst <$> lookupFun fun

declare :: MonadWriter [TopDef] m => Type -> String -> [Argument] -> m ()
declare t fun args = tell1 (DeclareDef t fun args)

define :: MonadWriter [TopDef] m => Type -> String -> [Argument] -> [BasicBlock] -> m ()
define t fun args b = tell1 (DefineDef t fun args b)

internalGlobalConstant :: MonadWriter [TopDef] m => Value -> Type -> Value -> m ()
internalGlobalConstant var ty const = tell1 (DefineGlobal $ var := InternalConstant ty const)

execLS :: Writer [TopDef] a -> Module
execLS = Module . execWriter

emptyBlockBuilder :: Int -> BlockBuilder
emptyBlockBuilder idb = BlockBuilder idb [] Nothing

execCS :: State CS a -> [BasicBlock]
execCS = snd . runCS

runCS :: State CS a -> (a, [BasicBlock])
runCS = second (map buildBlock . sortOn (_id . snd) . Map.assocs . _blockTable) . (`runState`iniState)

defineStrings :: MonadWriter [TopDef] m => [String] -> m (Map String (Type, Value))
defineStrings strs = do
  sequence_ [ internalGlobalConstant var (arrTy (length str + 1)) (StringLit str0)
            | (str, (_, var)) <- assocs, let str0 = endnull str]
  return (Map.fromList assocs)
  where
    assocs = [ (str, (arrTy (length str + 1), var))
             | (str, var) <- zip strs vars, let str0 = endnull str]
    arrTy len = Array len charType
    vars = [ GVar $ "glob_str_" ++  show i | i <- [0..]]

getStringPtr :: (MonadState CS m, MonadReader GlobalEnv m) => String -> m (Type, Value)
getStringPtr str = do
  (arrTy, var) <- fromJust . Map.lookup str <$> asks _strTable
  (stringType, ) <$> getelementptr arrTy var 0 0


iniState :: CS
iniState = CS {
  _labels = enumWords ['a'..'z']
  , _blockTable = Map.singleton entryLabel (BlockBuilder 0 [] Nothing)
  , _currentBlockLabel = entryLabel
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

-- | Custom label
label' :: MonadState CS m => String -> m Label
label' str = ((str ++ "_") ++) <$> label

-- | Internal jvl variable name
internalVar :: MonadState CS f => String -> f String
internalVar str = (str ++ ) <$> label' "_internal_var"

newBlockId :: MonadState CS m => m Int
newBlockId = do
  cs <- get
  let i = _nextBlockId cs
  put cs {_nextBlockId = i + 1}
  return i

startBlock :: MonadState CS m => Label -> m ()
startBlock l = do
  i <- newBlockId
  let b = emptyBlockBuilder i
  setBlock b l
  setCurrentBlock l

setCurrentBlock :: MonadState CS m => Label -> m ()
setCurrentBlock l = modify $ \cs -> cs {_currentBlockLabel = l}

getBlock :: MonadState CS m => Label -> m BlockBuilder
getBlock l = fromJust . Map.lookup l <$> gets _blockTable

getCurrentLabel :: MonadState CS m => m Label
getCurrentLabel = withCurrent return

setBlock :: MonadState CS m => BlockBuilder -> Label -> m ()
setBlock b l = modify $ \cs -> cs {_blockTable = Map.insert l b (_blockTable cs)}

modifyBlock :: MonadState CS m => (BlockBuilder -> BlockBuilder) -> Label -> m ()
modifyBlock f l = modify $ \cs -> cs {_blockTable = Map.adjust f l (_blockTable cs)}

withCurrent :: MonadState CS m => (Label -> m a) -> m a
withCurrent = (gets _currentBlockLabel >>=)

closeBlock :: MonadState CS m => Terminator -> Label -> m ()
closeBlock term l = do
  b <- getBlock l
  let b'
        | Just _ <- _terminator b = b
        | otherwise = b {_terminator = Just term}
  setBlock b' l

buildBlock :: (Label, BlockBuilder) -> BasicBlock
buildBlock (l, b@BlockBuilder{..})
  | Nothing <- _terminator = error $ "block not closed: " ++ show b
  | Just t <- _terminator = BasicBlock l (reverse _instructions) t

closeCurrentBlock :: MonadState CS m => Terminator -> m ()
closeCurrentBlock = withCurrent . closeBlock

pushScope :: MonadState CS m => m ()
pushScope = modify $ \cs -> cs {_varTable = mempty:_varTable cs}

popScope :: MonadState CS m => m ()
popScope = modify $ \cs -> cs {_varTable = tail (_varTable cs)}

withScope :: MonadState CS m => m a -> m a
withScope ma = pushScope >> ma <* popScope

-- | Returns the pointer to the declared variable.
declareVar :: MonadState CS m => Type -> String -> m Value
declareVar ty var = do
  ptr <- alloca1 ty
  insertVarToTable ty var ptr
  return ptr

insertVarToTable :: MonadState CS m => Type -> String -> Value -> m ()
insertVarToTable ty var ptr = do
  t:ts <- gets _varTable
  let t' = Map.insert var (ty, ptr) t
  modify $ \cs -> cs {_varTable = t':ts}

bindArg :: MonadState CS m => Type -> String -> Value -> m ()
bindArg = insertVarToTable

alloca1 :: MonadState CS m => Type -> m Value
alloca1 t = res (Alloca1 t)

store :: MonadState CS m => Type -> Value -> Value -> m ()
store ty val ptr = emitVoid (Store ty val (Pointer ty) ptr)

-- %l = load i64* %ptr ; ptr has type i64*, returns (i64, %l)
load :: MonadState CS m => Type -> Value -> m (Type, Value)
load retty ptr = (retty, ) <$> res (Load retty (Pointer retty) ptr)

lookupVar :: MonadState CS m => String -> m (Type, Value)
lookupVar var = do
  lu <- lookupMaps var <$> gets _varTable
  case lu of
    Just r@(_tyVar, _ptr) -> return r
    _                     -> error $ "Variable " ++ var ++ " not declared"

-- | var := val
storeToVar :: MonadState CS m => String -> Value -> m ()
storeToVar var val = do
  (tyVar, ptr) <- lookupVar var
  store tyVar val ptr

loadVar :: MonadState CS m => String -> m (Type, Value)
loadVar var = do
  (tyVar, ptr) <- lookupVar var
  load tyVar ptr

loadArrayElem :: MonadState CS m => (Type, Value) -> [(Type, Value)] -> m (Type, Value)
loadArrayElem var is = do
  (Pointer telem, ptrelem) <- getArrayElemPtr var is
  load telem ptrelem

storeArrayElem :: MonadState CS m => String -> [(Type, Value)] -> Value -> m ()
storeArrayElem var is val = do
  tptr <- loadVar var
  (Pointer telem, ptrelem) <- getArrayElemPtr tptr is
  store telem val ptrelem

-- | It calculates the pointer to an element of an array. It does no load any
-- data from memory.
--
-- The first argument is a pointer to the array.
-- The second argument are its indices.
getArrayElemPtr :: MonadState CS m => (Type, Value) -> [(Type, Value)] -> m (Type, Value)
getArrayElemPtr r is =
  go is r
  where
    go [] r = return r
    go ((ti, i):ixs) (t, ptr) = getelementptrix t ptr 0 1 ti i >>= go ixs
    -- NOTE: number 0: read
    -- http://llvm.org/docs/GetElementPtr.html#what-is-the-first-index-of-the-gep-instruction
    -- NOTE: number 1 is to index the actual array in the struct {i64, [0xt]}

-- | (arrayOfType telem, %val) -> [(int64, %dim)] -> (Pointer (arrayOfType telem), %ptr)
allocateArray :: MonadState CS m => Type -> [Int] -> m (Type, Value)
allocateArray _ [] = error "impossible"
allocateArray tyarr [dim] = do
  bytesptr <- callMalloc (8 + dim * sizeof (arrayElementType tyarr))
  res <- bitcast bytesptr tyarr
  lenptr <- snd <$> getArrayLenPtr res
  store int64Type (IntLit dim) lenptr
  return res
  where
    mkDim int = (int64Type, IntLit int)
    telem = arrayElementType tyarr
allocateArray tyarr dims = undefined

-- | Allocates the given number of bytes and sets them to 0.
callCalloc :: MonadState CS m => Int -> m (Type, Value)
callCalloc bytes =
  call bytePointerType "mycalloc"
  [(int64Type, IntLit 1), (int64Type, IntLit bytes)]

-- | Allocates the given number of bytes.
callMalloc :: MonadState CS m => Int -> m (Type, Value)
callMalloc bytes = call bytePointerType allocfun [(int64Type, IntLit bytes)]
  where
    allocfun = "mymalloc"

-- | The argument is the pointer to an array. (i.e. a pointer to a pointer to a struct)
getArrayLenPtr :: MonadState CS m => (Type, Value) -> m (Type, Value)
getArrayLenPtr (tyarr, arr) = (int64Type, ) <$> getelementptr (unPointer tyarr) arr 0 0

-- | The argument is the pointer to an array. (i.e. a pointer to a pointer to a struct)
loadArrayLen :: MonadState CS m => (Type, Value) -> m (Type, Value)
loadArrayLen arr = do
  lenptr <- snd <$> getArrayLenPtr arr
  load int64Type lenptr

emit :: MonadState CS m => Assigned Instruction -> m ()
emit i = withCurrent (modifyBlock appendInstr)
  where
    appendInstr (BlockBuilder ix is t)
      | Phi{} <- unassign i, not (null is) = error "phi must be the first in a block"
      | otherwise = BlockBuilder ix (i:is) t

unassign :: Assigned a -> a
unassign (_ := a) = a
unassign (NoAssigned a) = a

emitVoid :: MonadState CS m => Instruction -> m ()
emitVoid = emit . NoAssigned

voidType :: Type
voidType = VoidType

int64Type :: Type
int64Type = IntegerType 64

-- | indices must have type int32.
--
-- from the docs: When indexing into a (optionally packed) structure, only i32
-- integer constants are allowed ...
int32Type :: Type
int32Type = IntegerType 32

charType :: Type
charType = IntegerType 8

doubleType :: Type
doubleType = DoubleType

bytePointerType :: Type
bytePointerType = Pointer charType

-- | Returns the size in bytes.
--
-- Does not work for arrays because we always store 0 sized arrays although they
-- have more elements. [0 x int64]
sizeof :: Type -> Int
sizeof t
  | t == int64Type = 8
  | t == doubleType = 8
  | t == boolType = 1
  | isPointer t = 8
  | Struct ms <- t = sum (map sizeof ms)
  | Array _ _ <- t =  error "unknown"
  | otherwise = undefined

isPointer :: Type -> Bool
isPointer t
  | Pointer _ <- t = True
  | otherwise = False

-- | Given the type an element returns the type of the array.
arrayOfType :: Type -> Type
arrayOfType t = Pointer (Struct [int64Type, Array 0 t])

-- | Given the basic type and the number of dimensions returns the type of the array.
arrayOfBaseType :: Type -> Int -> Type
arrayOfBaseType bt ndims
  | ndims <= 0 = error "ndims <= 0"
  | ndims == 1 = arrayOfType bt
  | otherwise = arrayOfType (arrayOfBaseType bt (ndims - 1))

-- | Given the type of the array returns the type of an element.
arrayElementType :: Type -> Type
arrayElementType (Pointer (Struct [ix, Array 0 t]))
  | ix == int64Type = t
arrayElementType t = error $ "wrong type : " ++ show t

stringType :: Type
stringType = Pointer charType

boolType :: Type
boolType = IntegerType 1

fadd :: MonadState CS m => Value -> Value -> m Value
fadd a b = res (FAdd DoubleType a b)

fsub :: MonadState CS m => Value -> Value -> m Value
fsub a b = res (FSub DoubleType a b)

add :: MonadState CS m => Value -> Value -> m Value
add a b = res (Add int64Type a b)

sub :: MonadState CS m => Value -> Value -> m Value
sub a b = res (Sub int64Type a b)

mul :: MonadState CS m => Value -> Value -> m Value
mul a b = res (Mul int64Type a b)

fmul :: MonadState CS m => Value -> Value -> m Value
fmul a b = res (FMul DoubleType a b)

sdiv :: MonadState CS m => Value -> Value -> m Value
sdiv a b = res (SDiv int64Type a b)

fdiv :: MonadState CS m => Value -> Value -> m Value
fdiv a b = res (FDiv DoubleType a b)

srem :: MonadState CS m => Value -> Value -> m Value
srem a b = res (SRem int64Type a b)

land :: MonadState CS m => Type -> Value -> Value -> m Value
land t a b = res (And t a b)

lor :: MonadState CS m => Type -> Value -> Value -> m Value
lor t a b = res (Or t a b)

lxor :: MonadState CS m => Type -> Value -> Value -> m Value
lxor t a b = res (Xor t a b)

call :: MonadState CS m => Type -> String -> [(Type, Value)] -> m (Type, Value)
call t f args = (t, ) <$> res (Call t f args)

icmp :: MonadState CS m => IComparison -> Type -> Value -> Value -> m (Type, Value)
icmp cmp ty a b = (boolType, ) <$> res (ICmp cmp ty a b)

fcmp :: MonadState CS m => FComparison -> Type -> Value -> Value -> m (Type, Value)
fcmp cmp ty a b = (boolType, ) <$> res (FCmp cmp ty a b)

br :: MonadState CS m => Label -> m ()
br l = closeCurrentBlock (Br l)

brCond :: MonadState CS m => Value -> Label -> Label -> m ()
brCond val ltrue lfalse = closeCurrentBlock (BrCond val ltrue lfalse)

callVoid :: MonadState CS m => String -> [(Type, Value)] -> m ()
callVoid f args = emitVoid (Call VoidType f args)

ret :: MonadState CS m => Type -> Value -> m ()
ret ty val = closeCurrentBlock (Ret ty val)

retVoid :: MonadState CS m => m ()
retVoid = closeCurrentBlock RetVoid

select :: MonadState CS m => Value -> (Type, Value) -> (Type, Value) -> m Value
select c (t1, v1) (t2, v2) = res (Select boolType c t1 v1 t2 v2)

phi :: MonadState CS m => Type -> [(Value, Label)] -> m (Type, Value)
phi t assocs = (t, ) <$> res (Phi t assocs)

unreachable :: MonadState CS m => m ()
unreachable = emitVoid Unreachable

getelementptr :: MonadState CS m => Type -> Value -> Int -> Int -> m Value
getelementptr ty ptr ix1 ix2 = res (
  Getelementptr ty ptr
    int32Type (IntLit ix1) int32Type (IntLit ix2))

getelementptrix :: MonadState CS m =>
  Type -> Value -> Int -> Int -> Type -> Value -> m (Type, Value)
getelementptrix typtrarr ptr ix1 ix2 t3 ix3 = (Pointer (arrayElementType typtrarr), )
  <$> res (
  Getelementptrix (unPointer typtrarr) typtrarr ptr int32Type (IntLit ix1) int32Type (IntLit ix2)
  t3 ix3)

unPointer (Pointer t) = t
unPointer _ = error $ "unpointer"

-- | YOLO type cast. I only use it for malloc/calloc
bitcast :: MonadState CS m => (Type, Value) -> Type -> m (Type, Value)
bitcast (t1, v1) t2 = (t2, ) <$> res (Bitcast t1 v1 t2)

verbatim :: MonadState CS m => String -> m ()
verbatim = emitVoid . Verbatim

newLocal :: MonadState CS m => m Value
newLocal = LVar <$> label

res :: MonadState CS m => Instruction -> m Value
res i = do
  r <- newLocal
  emit (r := i)
  return r
