{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE MultiWayIf          #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE ViewPatterns        #-}
module Javalette.CodeGenerator (codeGen) where

import           Control.Monad.Reader
import           Control.Monad.State
import           Control.Monad.Writer
import           Data.Bifunctor
import qualified Data.Map                       as Map

import           Extra
import           Javalette.Grammar.AbsJavalette
import           Javalette.TypeChecker          (reachRet, staticEvalBool,
                                                 unArrayDim, unArrayIx,
                                                 unArrayType)
import           LLVM.Gen                       as IR
import qualified LLVM.IR                        as IR


codeGen :: Program -> IR.Module
codeGen p@(Prog ds) = execLS $ do
  strTable <- defineStrings globalStrings
  (`runReaderT` glenv strTable) $ do
    externals
    mapM_ genTopDef ds
  where
    glenv :: Map.Map String (IR.Type, IR.Value) -> GlobalEnv
    glenv = mkGEnv funTable
      where
        funTable = Map.union importedFuns (Map.fromList (map funSig ds))
        funSig (FnDef (mapType -> t) (Ident fun) (map getArgType -> tys) _) =
          (fun, (t, tys))
        getArgType (Argument ty _) = mapType ty
    externals = sequence_ [
      declare retty fun args | (fun, (retty, args)) <- externalSigs]
    globalStrings = collectStrings p
    importedFuns = Map.fromList [(fun, (retty, map fst args))
                                | (fun, (retty, args)) <- externalSigs]
    externalSigs = [
      ("printInt", (voidType, [(int64Type, "n")]))
      , ("printDouble", (voidType, [(doubleType, "d")]))
      , ("printString", (voidType, [(stringType, "ptr")]))
      , ("readInt", (int64Type, []))
      , ("readDouble", (doubleType, []))
      , ("mycalloc", (bytePointerType, [(int64Type, "k"), (int64Type, "size")]))
      , ("mymalloc", (bytePointerType, [(int64Type, "bytes")]))
      ]

-- | Collects all string literals in a program. String literals can only appear
-- in printString(str).
collectStrings :: Program -> [String]
collectStrings (Prog ds) = concatMap godef ds
  where
    godef (FnDef _ _ _ (Block s)) = concatMap gostm s
    gostm s = case s of
      BStmt (Block ss) -> concatMap gostm ss
      Cond _ s         -> gostm s
      CondElse _ a b   -> concatMap gostm [a, b]
      While _ s        -> gostm s
      SExp e           -> goexp e
      _                -> []
    goexp e = case e of
      EApp _ [EString s] -> [s]
      _                  -> []

genTopDef :: (MonadReader GlobalEnv m, MonadWriter [IR.TopDef] m) => TopDef -> m ()
genTopDef (FnDef (mapType -> t) (Ident fun) args (Block body)) = do
  genv <- ask
  let (rargs, blocks) = gbody genv
  define t fun rargs blocks
  where
    argtypes = map (\(Argument ty _) -> mapType ty) args
    bindArgu (Argument (mapType -> ty) (Ident var)) reg = do
      ptr <- declareVar ty var
      storeToVar var (IR.LVar reg)
      return (ty, ptr)
    gbody env = runCS $ (`runReaderT` env) $ do
      argptrs <- replicateM (length args) label
      zipWithM_ bindArgu args argptrs
      genStmts body
      when (t == voidType) retVoid
      return $ zip argtypes argptrs

genStmts :: forall m. (MonadReader GlobalEnv m, MonadState CS m) => [Stmt] -> m ()
genStmts [] = return ()
genStmts (s:ss) = case s of
  SExp e            -> genVoidExp e >> genStmts ss
  Decl ty items     -> gdecl ty items >> genStmts ss
  Ass  lhs e        -> gass lhs e >> genStmts ss
  Return e          -> gret e
  Empty             -> return () >> genStmts ss
  BStmt (Block b)   -> withScope (genStmts b) >> genStmts ss
  VReturn           -> retVoid
  Cond c t          -> gcond c t >> genStmts ss
  CondElse c t f    -> gcondelse c t f >> genStmts ss
  While c w         -> gwhile c w
  Incr (Ident var)  -> incr var >> genStmts ss
  Decr (Ident var)  -> decr var >> genStmts ss
  SIter t var arr s -> giter t var arr s >> genStmts ss
  where
    decr var = do
      (ty, val) <- loadVar var
      r <- sub val (one ty)
      storeToVar var r
    incr var = do
      (ty, val) <- loadVar var
      r <- add (one ty) val
      storeToVar var r
    initItem :: Type -> Item -> m ()
    initItem (mapType -> t) i = case i of
      NoInit (Ident var) -> do
        void $ declareVar t var
        initVar t var
          where
            initVar t var
              | t == int64Type = genStmts [ass (ELitInt 0)]
              | t == doubleType = genStmts [ass (ELitDouble 0)]
              | t == boolType = genStmts [ass ELitFalse]
              | otherwise = return ()
              where ass = Ass (LhsIdent (Ident var))
      Init (Ident var) e -> do
        vexp <- genExp' e
        void $ declareVar t var
        storeToVar var vexp
    gdecl ty = mapM_ (initItem ty)
    gret e = do
      (ty, res) <- genExp e
      ret ty res
    gass lhs e =
      case lhs of
        LhsIdent (Ident var) -> gassvar var
        LhsArray (Ident var) (map unArrayIx -> eixs) -> do
          ixs <- mapM genExp eixs
          re <- genExp' e
          storeArrayElem var ixs re
       where
         gassvar var = do
           res <- genExp' e
           storeToVar var res
    gcondelse c t f
     | Just False <- sc = withScope (genStmts [f])
     | Just True <- sc = withScope (genStmts [t])
     | otherwise = do
         rc <- genExp' c
         ltrue <- label' "iftrue"
         lfalse <- label' "iffalse"
         lend <- label' "endif"
         brCond rc ltrue lfalse
         startBlock ltrue
         withScope (genStmts [t])
         unless rets (br lend)
         startBlock lfalse
         withScope (genStmts [f])
         unless rets (br lend >> startBlock lend)
      where sc = staticEvalBool c
            rets = reachRet (CondElse c t f)
    gcond c s
      | Just False <- sc = return ()
      | Just True <- sc = withScope (genStmts [s])
      | otherwise = do
          rc <- genExp' c
          ltrue <- label' "iftrue"
          lend <- label' "endif"
          brCond rc ltrue lend
          startBlock ltrue
          withScope $ genStmts [s]
          unless rets (br lend >> startBlock lend)
            where sc = staticEvalBool c
                  rets = reachRet (Cond c s)
    gwhile c s
      | Just False <- sc = genStmts ss
      | Just True <- sc = do
          lbody <- label' "while"
          br lbody
          startBlock lbody
          withScope (genStmts [s])
          unless rets (br lbody)
      | otherwise = do
          lcond <- label' "cond"
          lbody <- label' "body"
          lend <- label' "endwhile"
          br lcond

          startBlock lcond
          rc <- genExp' c
          brCond rc lbody lend

          startBlock lbody
          withScope (genStmts [s])
          br lcond

          unless rets (startBlock lend >> genStmts ss)
      where sc = staticEvalBool c
            rets = reachRet (While c s)
    -- for (t v : a) s ===
    -- int ix = 0;
    -- int len = a.length
    -- while (ix < a.length) {v = a[ix]; s; ix++;}
    giter tvar itVar earr body = do
      arrVar <- Ident <$> internalVar "arr" -- needed to avoid calculating multiple types earr.
      ixVar <- Ident <$> internalVar "ix"
      lenVar <- Ident <$> internalVar "len"  -- not strictly needed by I prefer to have it.

      genStmts [Decl (Array tvar) [Init arrVar earr]]
      genStmts [Decl Int [Init lenVar (ELength (EVar arrVar)), NoInit ixVar]] -- ix initialized to 0 automatically.

      let cond = ERel (EVar ixVar) LTH (EVar lenVar)
          itbody = BStmt $ Block [
            Decl tvar [Init itVar(EArrIx (EVar arrVar) [ArrIx (EVar ixVar)])] -- v = a[ix]
            , body
            , Incr ixVar -- ++ix;
            ]
      genStmts [While cond itbody]


mapType :: Type -> IR.Type
mapType t = case t of
  Int                  -> int64Type
  Double               -> doubleType
  Void                 -> voidType
  Bool                 -> boolType
  String               -> stringType
  Array (mapType -> r) -> arrayOfType r

genVoidExp :: forall m. (MonadReader GlobalEnv m, MonadState CS m) => Expr -> m ()
genVoidExp e = case e of
  EApp (Ident fun) args -> do
    retty <- lookupRetType fun
    if retty == voidType
      then gvoidapp fun args
      else void (genExp e)
  _ -> void (genExp e)
  where
    gvoidapp fun args = do
      rargs <- mapM genExp args
      callVoid fun rargs

genExp' :: (MonadReader GlobalEnv m, MonadState CS m) => Expr -> m IR.Value
genExp' e = snd <$> genExp e

genExp :: forall m. (MonadReader GlobalEnv m, MonadState CS m) => Expr -> m (IR.Type, IR.Value)
genExp e = case e of
  ELitInt int           -> return (int64Type, IR.IntLit (fromInteger int))
  ELitDouble d          -> return (doubleType, IR.DoubleLit d)
  EAdd a op b           -> gadd a op b
  EApp (Ident fun) args -> gapp fun args
  EVar (Ident var)      -> loadVar var
  ELitTrue              -> return (boolType, IR.IntLit 1)
  ELitFalse             -> return (boolType, IR.IntLit 0)
  Neg a                 -> gneg a
  Not a                 -> gnot a
  ERel a rel b          -> grel a rel b
  EMul a op b           -> gmul a op b
  EAnd a b              -> glorand True a b
  EOr a b               -> glorand False a b
  EString str           -> getStringPtr str
  EArrInit t ixs        -> garrini t (map unArrayDim ixs)
  ELength a             -> genExp a >>= loadArrayLen
  EArrIx e ixs          -> garrix e ixs
  where
    grel a rel b = do
      (ty, ra) <- genExp a
      rb <- genExp' b
      let icmp' r = icmp r ty ra rb
          fcmp' r = fcmp r ty ra rb
          irrel = mapRelOp rel ty
      either icmp' fcmp' irrel
    gneg a = do
      (ty, re) <- genExp a
      let z = zero ty
      if
        | int64Type == ty -> (ty, ) <$> sub z re
        | doubleType == ty -> (ty, ) <$> fsub z re
        | otherwise -> error "neg"
    zero ty =  numlit ty 0
    gnot a = do
      ra <- genExp' a
      icmp IR.Eq boolType ra (IR.IntLit 0)
    gadd a op b = do
      (ty, ra) <- genExp a
      rb <- genExp' b
      case op of
        Plus
          | ty == int64Type -> (int64Type, ) <$> add ra rb
          | ty == doubleType -> (doubleType, ) <$> fadd ra rb
          | otherwise -> error "type error"
        Minus
          | ty == int64Type -> (int64Type, ) <$> sub ra rb
          | ty == doubleType -> (doubleType, ) <$> fsub ra rb
          | otherwise -> error "minus"
    gmul a op b = do
      (ty, ra) <- genExp a
      rb <- genExp' b
      case op of
        Times
          | ty == int64Type -> (int64Type, ) <$> mul ra rb
          | ty == doubleType -> (doubleType, ) <$> fmul ra rb
          | otherwise -> error "times"
        Div
          | ty == int64Type -> (int64Type, ) <$> sdiv ra rb
          | ty == doubleType -> (doubleType, ) <$> fdiv ra rb
          | otherwise -> error "div"
        Mod
          | ty == int64Type -> (int64Type, ) <$> srem ra rb
          | otherwise -> error "mod"
    glorand isAnd a b = do
      lop2 <- label' "op2"
      lend <- label' "endAndOr"
      ra <- genExp' a
      lop1 <- getCurrentLabel
      if isAnd
        then brCond ra lop2 lend
        else brCond ra lend lop2
      startBlock lop2
      rb <- genExp' b
      lop2end <- getCurrentLabel
      br lend
      startBlock lend
      phi boolType [(ra, lop1), (rb, lop2end)]
    gapp :: String -> [Expr] -> m (IR.Type, IR.Value)
    gapp fun args = do
      rargs <- mapM genExp args
      retty <- lookupRetType fun
      if
        | retty == voidType -> error "void expression"
        | otherwise         -> call retty fun rargs
    mapRelOp :: RelOp -> IR.Type -> Either IR.IComparison IR.FComparison
    mapRelOp rel ty = case rel of
      LTH -> sel (IR.SLT, IR.OLT)
      LE  -> sel (IR.SLE, IR.OLE)
      GTH -> sel (IR.SGT, IR.OGT)
      GE  -> sel (IR.SGE, IR.OGE)
      EQU -> sel (IR.Eq, IR.OEq)
      NE  -> sel (IR.NotEq, IR.ONE)
      where sel
              | IR.IntegerType _ <- ty = Left . fst
              | IR.DoubleType <- ty = Right . snd
              | otherwise = error $ "cannot compare things of type " ++ show ty
    -- | Returns a pointer to an allocated array in the heap
    garrini (mapType -> basetype) dims =
      allocateArray (arrayOfBaseType basetype (length dims)) dims
    garrix a (map unArrayIx -> eixs) = do
      ixs <- mapM genExp eixs
      ra <- genExp a
      loadArrayElem ra ixs

one :: IR.Type -> IR.Value
one ty = numlit ty 1

numlit :: IR.Type -> Int -> IR.Value
numlit ty n = case ty of
  IR.DoubleType    -> IR.DoubleLit $ fromIntegral n
  IR.IntegerType _ -> IR.IntLit n
  _                -> error "not a numeric type"
