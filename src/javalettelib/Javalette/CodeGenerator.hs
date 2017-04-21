{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE ViewPatterns        #-}
module Javalette.CodeGenerator (codeGen) where

import           Control.Monad.State
import           Control.Monad.Writer

import           Javalette.Grammar.AbsJavalette
import           Javalette.TypeChecker          (staticEvalBool)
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
      genStmts body
      when (t == IR.VoidType) mayRetVoid
    gbody' = execCS $ do
      a <- call int64 "readInt" []
      callVoid "printInt" [(int64, a)]
      closeCurrentBlock (IR.Ret int64 (IR.IntLit 0))
      return ()

genStmts :: forall m. MonadState CS m => [Stmt] -> m ()
genStmts [] = return ()
genStmts (s:ss) = case s of
  SExp e            -> genVoidExp e >> genStmts ss
  Decl ty items     -> gdecl ty items >> genStmts ss
  Ass (Ident var) e -> gass var e >> genStmts ss
  Return e          -> gret e
  Empty             -> return () >> genStmts ss
  BStmt (Block ss)  -> withScope (genStmts ss) >> genStmts ss
  VReturn           -> retVoid
  Cond c t          -> gcond c t >> genStmts ss
  CondElse c t f    -> gcondelse c t f >> genStmts ss
  _                 -> undefined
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
    gcondelse c t f
     | Just False <- sc = withScope (genStmts [f])
     | Just True <- sc = withScope (genStmts [t])
     | otherwise = do
         rc <- snd <$> genExp c
         ltrue <- label' "iftrue"
         lfalse <- label' "iffalse"
         lend <- label' "endif"
         brCond rc ltrue lfalse
         startBlock ltrue
         withScope (genStmts [t])
         br lend
         startBlock lfalse
         withScope (genStmts [f])
         br lend
         startBlock lend
      where sc = staticEvalBool c
    gcond c s
      | Just False <- sc = return ()
      | Just True <- sc = withScope (genStmts [s])
      | otherwise = do
          rc <- snd <$> genExp c
          ltrue <- label' "iftrue"
          lend <- label' "endif"
          brCond rc ltrue lend
          startBlock ltrue
          withScope $ genStmts [s]
          br lend
          startBlock lend
            where sc = staticEvalBool c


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
  ELitDouble d          -> return (IR.DoubleType, IR.DoubleLit d)
  EAdd a op b           -> gadd a op b
  EApp (Ident fun) args -> gapp fun args
  EVar (Ident var)      -> loadVar var
  ELitTrue              -> return (bool, IR.IntLit 1)
  ELitFalse             -> return (bool, IR.IntLit 0)
  Neg a                 -> gneg a
  Not a                 -> gnot a
  ERel a rel b          -> grel a rel b
  _                     -> undefined
  where
    grel a rel b = do
      (ty, ra) <- genExp a
      rb <- snd <$> genExp b
      let icmp' r = icmp r ty ra rb
          fcmp' r = fcmp r ty ra rb
          irrel = mapRelOp rel ty
      (ty, ) <$> either icmp' fcmp' irrel
    gneg a = do
      (ty, re) <- genExp a
      let z = zero ty
      (ty, ) <$> sub z re
    numlit ty n = case ty of
      IR.DoubleType    -> IR.DoubleLit $ fromIntegral n
      IR.IntegerType _ -> IR.IntLit n
      _                -> error "not a numeric type"
    zero ty =  numlit ty 0
    one ty = numlit ty 1
    gnot a = do
      ra <- snd <$> genExp a
      (bool, ) <$> add (one bool) ra -- TODO: negation not tested
    gadd a op b = do
      (ty, ra) <- genExp a
      rb <- snd <$> genExp b
      case op of
        Plus
          | ty == int64 -> (int64, ) <$> add ra rb
          | otherwise -> undefined
        Minus
          | ty == int64 -> (int64, ) <$> sub ra rb
          | otherwise -> undefined
    gapp :: String -> [Expr] -> m (IR.Type, IR.Value)
    gapp fun args = do
      rargs <- mapM genExp args
      retty <- lookupRetType fun
      case retty of
        IR.VoidType -> error "void expression"
        _           -> undefined
    mapRelOp :: RelOp -> IR.Type -> Either IR.IComparison IR.FComparison
    mapRelOp rel ty = case rel of
      LTH -> p (IR.SLT, IR.OLT)
      LE  -> p (IR.SLE, IR.OLE)
      GTH -> p (IR.SGT, IR.OGT)
      GE  -> p (IR.SGE, IR.OGE)
      EQU -> p (IR.Eq, IR.OEq)
      NE  -> p (IR.NotEq, IR.ONE)
      where p
              | IR.IntegerType _ <- ty = Left . fst
              | IR.DoubleType <- ty = Right . snd
              | otherwise = undefined
