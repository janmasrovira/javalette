{-# LANGUAGE ViewPatterns #-}
module Javalette.CodeGenerator (codeGen) where

import           Control.Monad.State
import           Data.Bifunctor

import           Javalette.Grammar.AbsJavalette hiding (Type)
import qualified Javalette.Grammar.AbsJavalette as J
import           LLVM.Gen
import           LLVM.IR


data GenError = E

codeGen :: Program -> Module
codeGen = undefined

-- codeGen :: Program -> Module
-- codeGen = runLLVM (emptyModule "mymodule") . genProgram

-- genProgram :: Program -> LLVM ()
-- genProgram (Prog ds) = mapM_ genTopDef ds

-- genExternals :: LLVM ()
-- genExternals = sequence_ [
--   external VoidType "printInt" [(inttype, Name "x")]
--   , external inttype "readInt" []
--   ]

-- mapType :: J.Type -> Type
-- mapType t = case t of
--   Int    -> inttype
--   Double -> doubletype
--   Void   -> VoidType
--   Bool   -> booltype
--   _      -> error "mapType"

-- genTopDef :: TopDef -> LLVM ()
-- genTopDef (FnDef ty (Ident name) args body) = dd
--   where
--     dd = define (mapType ty) name dargs gfun
--     dargs = [second Name (argt a)  | a <- args ]
--     argt (Argument ty (Ident arg)) = (mapType ty, arg)
--     gfun = createBlocks $ execCodegen $ do
--       entry <- addBlock entryBlockName
--       setBlock entry
--       mapM addArg args
--       genFunBody body
--         where
--           addArg (argt -> (ty, argstr)) = do
--             var <- alloca ty
--             store var (local (Name argstr))
--             assign argstr var


-- voidConst :: Operand
-- voidConst = ConstantOperand $ C.Null VoidType

-- genFunBody :: Blk -> Codegen ()
-- genFunBody (Block ss) = do
--   mapM_ genStmt ss
--   void $ ret voidConst

-- genStmt :: Stmt -> Codegen ()
-- genStmt s = case s of
--   Empty -> return ()
--   _     -> return ()
