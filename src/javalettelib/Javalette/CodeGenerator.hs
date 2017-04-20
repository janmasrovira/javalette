{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE ViewPatterns        #-}
module Javalette.CodeGenerator (codeGen) where

import           Control.Monad.State
import           Control.Monad.Writer

import           Javalette.Grammar.AbsJavalette
import           LLVM.Gen
import qualified LLVM.IR                        as IR


codeGen :: Program -> IR.Module
codeGen (Prog ds) = execLS $ do
  externals
  mapM_ genTopDef ds
  where
    externals = sequence_ [
      declare IR.VoidType "printInt" [(int64, "n")]
      , declare int64 "readInt" []
      ]

genTopDef :: MonadWriter [IR.TopDef] m => TopDef -> m ()
genTopDef (FnDef (mapType -> t) (Ident fun) args (Block body)) =
  define t fun [] gbody
  where
    gbody = execCS $ do
      mapM_ genStmt body
      when (t == IR.VoidType) mayRetVoid
    gbody' = execCS $ do
      a <- call int64 "readInt" []
      callVoid "printInt" [(int64, a)]
      closeCurrentBlock (IR.Ret int64 (IR.IntLit 0))
      return ()

genStmt :: forall m. MonadState CS m => Stmt -> m ()
genStmt s = case s of
  SExp e            -> genVoidExp e
  Decl ty items     -> gdecl ty items
  Ass (Ident var) e -> gass var e
  Return e          -> gret e
  stm               -> return ()
  where
    initItem :: Type -> Item -> m ()
    initItem (mapType -> t) i = case i of
      NoInit (Ident var) -> void $ declareVar t var
      Init (Ident var) e -> do
        void $ declareVar t var
        vexp <- snd <$> genExp e
        storeToVar var vexp
    gdecl ty = mapM_ (initItem ty)
    gret e = do
      (ty, res) <- genExp e
      ret ty res
    gass var e = do
      res <- snd <$> genExp e
      storeToVar var res


mapType :: Type -> IR.Type
mapType t = case t of
  Int    -> int64
  Double -> IR.DoubleType
  Void   -> IR.VoidType
  Bool   -> bool
  _      -> error "mapType"

lookupRetType :: Monad m => String -> m IR.Type
lookupRetType fun = return IR.VoidType

genVoidExp :: forall m. MonadState CS m => Expr -> m ()
genVoidExp e = case e of
  EApp (Ident fun) args -> do
    retty <- lookupRetType fun
    if retty == IR.VoidType
      then gvoidapp fun args
      else void $ genExp e
  _ -> void $ genExp e
  where
    gvoidapp fun args = do
      rargs <- mapM genExp args
      callVoid fun rargs

genExp :: forall m. MonadState CS m => Expr -> m (IR.Type, IR.Value)
genExp e = case e of
  ELitInt int           -> return (int64, IR.IntLit (fromInteger int))
  EAdd a op b           -> gadd a op b
  EApp (Ident fun) args -> gapp fun args
  EVar (Ident var)      -> loadVar var
  _                     -> return (int64, IR.IntLit 0)
  where
    gadd a op b = do
      (ty, ra) <- genExp a
      rb <- snd <$> genExp b
      case op of
        Plus
          | ty == int64 -> (int64, ) <$> add ra rb
          | otherwise -> undefined
        Minus -> undefined
    gapp :: String -> [Expr] -> m (IR.Type, IR.Value)
    gapp fun args = do
      rargs <- mapM genExp args
      retty <- lookupRetType fun
      case retty of
        IR.VoidType -> error "void expression"
        _           -> undefined

