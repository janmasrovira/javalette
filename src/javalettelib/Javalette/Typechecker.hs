{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns        #-}
module Javalette.Typechecker where

import           Control.Monad
import           Control.Monad.Except
import           Control.Monad.Reader
import           Data.Map                       (Map)
import qualified Data.Map                       as Map
import           Extra
import           Javalette.Grammar.AbsJavalette

data Error =
  Internal String
 | FunNotDef Ident
 | DupFunDef Ident
 | DupVarDef Ident
 | VarNotDef Ident
 | MainNotDef
 | WrongType Type Expr Type -- expected expr found
 | VoidRet
 | WrongArgs Ident [[Type]] [Type]
 | MissingReturn Ident
 deriving (Show)

type VarTable = Map Ident (Level, Type)
type VarLookup = Ident -> Maybe Type
type TypeSignature = ([Type], Type)
type FunTable = Map Ident TypeSignature
type Level = Int

predefinedFunTable :: FunTable
predefinedFunTable = Map.fromList [
  (Ident "printInt", ([Int], Void))
  , (Ident "printDouble", ([Double], Void))
  , (Ident "readInt", ([], Int))
  , (Ident "readDouble", ([], Double))
  , (Ident "printString", ([String], Void))
  ]

errDupFunDef :: MonadError Error m => Ident -> m a
errDupFunDef = throwError . DupFunDef

errDupVarDef :: MonadError Error m => Ident -> m a
errDupVarDef = throwError . DupVarDef

errFunNotDef :: MonadError Error m => Ident -> m a
errFunNotDef = throwError . FunNotDef

errMainNotDef :: MonadError Error m => m a
errMainNotDef = throwError MainNotDef

errVarNotDef :: MonadError Error m => Ident -> m a
errVarNotDef = throwError . VarNotDef

errBadArgs :: MonadError Error m => Ident -> [[Type]] -> [Type] -> m a
errBadArgs fun expected given =
  throwError (WrongArgs fun expected given)

errWrongType :: MonadError Error m => Type -> Expr -> Type -> m a
errWrongType expected e found = throwError (WrongType expected e found)

errVoidRet :: MonadError Error m => m a
errVoidRet = throwError VoidRet

errMissingRet :: MonadError Error m => Ident -> m a
errMissingRet = throwError . MissingReturn

argType :: Arg -> Type
argType (Argument t _) = t

-- | Scans the types of all definitions.
buildFunTable :: MonadError Error m => Program -> m FunTable
buildFunTable (Prog ds) = foldM addDef predefinedFunTable ds
  where
    addDef t (FnDef ty name args _) =
      case insertLookup name signature t of
        (Nothing, t') -> return t'
        _             -> errDupFunDef name
      where
        signature = (map argType args, ty)

-- | Add a variable to the table.
addVar :: MonadError Error m => Level -> VarTable -> Ident -> Type -> m VarTable
addVar lvl vt var t = case Map.lookup var vt of
  Nothing -> insertVar
  Just (lvl', _)-> if lvl' == lvl
    then errDupVarDef var
    else insertVar
  where
    insertVar = return $ Map.insert var (lvl, t) vt

-- | Create a function lookup from a table.
varLookup :: VarTable -> VarLookup
varLookup vt var = snd <$> Map.lookup var vt

-- | Checks that a program is type-correct.
checkProgram :: MonadError Error m => Program -> m ()
checkProgram p@(Prog ds) = do
  ft <- buildFunTable p
  checkMain ft
  mapM_ (checkDef ft) ds

-- | Checks that the main function is defined.
checkMain :: MonadError Error m => FunTable -> m ()
checkMain ft = case Map.lookup mainFun ft of
  Just ([], Int) -> return ()
  _              -> errMainNotDef
  where mainFun = Ident "main"

-- | Checks that a definition is type-correct.
checkDef :: forall m. MonadError Error m => FunTable -> TopDef -> m ()
checkDef ft (FnDef ret fun args (Block s)) = do
  targs <- foldM addArg Map.empty args
  void $ checkStmts ret ft targs s
  unless (ret == Void) (checkReachRet fun s)
    where
      addArg :: VarTable -> Arg -> m VarTable
      addArg vt (Argument t var) = addVar 0 vt var t

-- | Checks that a sequence of statements are type-correct.
checkStmts :: MonadError Error m => Type -> FunTable -> VarTable -> [Stmt] -> m VarTable
checkStmts ret ft = foldM (checkStmt ret ft)

-- | Checks that each branch has a return.
checkReachRet :: forall m. MonadError Error m => Ident -> [Stmt] -> m ()
checkReachRet fun ss = unless (any reachRet ss) (errMissingRet fun)
  where
    reachRet :: Stmt -> Bool
    reachRet s = case s of
      Return _            -> True
      BStmt (Block b) -> any reachRet b
      CondElse c a b -> case staticEvalBool c of
        Nothing    -> all reachRet [a, b]
        Just True  -> reachRet a
        Just False -> reachRet b
      Cond (staticEvalBool -> Just True) a -> reachRet a
      While (staticEvalBool -> Just True) a -> reachRet a
      _                -> False
    staticEvalBool :: Expr -> Maybe Bool
    staticEvalBool e = case e of
      ELitTrue  -> Just True
      ELitFalse -> Just False
      _         -> Nothing

-- | Checks that a statement is type-correct.
checkStmt :: forall m. MonadError Error m => Type -> FunTable -> VarTable -> Stmt -> m VarTable
checkStmt ret ft vartable stmt = runReaderT (go vartable stmt) 0
  where
    go :: VarTable -> Stmt -> ReaderT Level m VarTable
    go vt s =
      case s of
        Empty -> return vt
        SExp e -> tcExp e >> return vt
        BStmt (Block b) -> foldM_ go1 vt b >> return vt
        Decl ty itms -> foldM checkItem vt itms
          where checkItem vtac itm = do
                  lvl <- ask
                  case itm of
                    NoInit var -> addVar lvl vtac var ty
                    Init var e -> do
                      checkExpr (varLookup vtac) ft e ty
                      addVar lvl vtac var ty
        Ass var e -> do
          let vl = varLookup vt
          ty <- lookupVarType vl var
          checkExpr vl ft e ty
          return vt
        VReturn
          | ret == Void -> return vt
          | otherwise -> errVoidRet
        Return e -> do
          checkExpr (varLookup vt) ft e ret
          return vt
        Cond c b -> do
          checkCond c
          go vt b
        CondElse c s1 s2 -> do
          checkCond c
          go1 vt s1
          go1 vt s2
        While c b -> do
          checkCond c
          go1 vt b
        Incr var -> do
          typ <- lookupVarType (varLookup vt) var
          go vt (desugarIncr typ var)
        Decr var -> do
          typ <- lookupVarType (varLookup vt) var
          go vt (desugarDecr typ var)
      where
        checkCond e = checkExpr (varLookup vt) ft e Bool
        tcExp = inferExpr (varLookup vt) ft
        oneOfType typ =
          case typ of
            Double -> ELitDouble 1
            Int    -> ELitInt 1
            _      -> error $ show typ ++ " is not a numeric type"
        desugarIncr ty var = Ass var (EAdd (EVar var) Plus (oneOfType ty))
        desugarDecr ty var = Ass var (EAdd (EVar var) Minus (oneOfType ty))
        go1 vt' s' = local (+1) (go vt' s')

-- | Checks that an expression is type-correct and it has the given type.
checkExpr :: MonadError Error m => VarLookup -> FunTable -> Expr -> Type -> m ()
checkExpr vl ft e expected = do
  t <- inferExpr vl ft e
  unless (t == expected) (errWrongType expected e t)

-- | Lookup the type of a variable.
lookupVarType :: MonadError Error m => VarLookup -> Ident -> m Type
lookupVarType vl var = maybe (errVarNotDef var) return (vl var)

-- | Infer the type of an expression.
inferExpr :: forall m. MonadError Error m => VarLookup -> FunTable -> Expr -> m Type
inferExpr vl ft e' = case e' of
  ELitTrue     -> return Bool
  ELitFalse    -> return Bool
  ELitInt _    -> return Int
  ELitDouble _ -> return Double
  EString _ -> return String
  EVar var -> withVarType var return
  EApp f e2 -> case Map.lookup f ft of
    Just (fargs, ret) -> do
      t2 <- mapM (inferExpr vl ft) e2
      if t2 == fargs
        then return ret
        else errBadArgs f [fargs] t2
    _ -> errFunNotDef f
  EMul e1 op e2 -> binNumOp (Right op) e1 e2
  EAdd e1 op e2 -> binNumOp (Left op) e1 e2
  Neg e -> unNumOp (Ident "neg") e
  Not e -> unBoolOp (Ident "not") e
  ERel e1 rel e2 -> binRel (Ident (show rel)) e1 e2
  EAnd e1 e2 -> binBoolOp (Ident "(&&)") e1 e2
  EOr e1 e2 -> binBoolOp (Ident "(||)") e1 e2
  where
    withVarType :: Ident -> (Type -> m a) -> m a
    withVarType var f = lookupVarType vl var >>= f
    binBoolOp op e1 e2 = do
      t1 <- inferExpr vl ft e1
      t2 <- inferExpr vl ft e2
      case (t1, t2) of
        (Bool, Bool) -> return Bool
        _            -> errBadArgs op [[Bool, Bool]] [t1, t2]
    binRel op e1 e2 = do
      t1 <- inferExpr vl ft e1
      t2 <- inferExpr vl ft e2
      case (t1, t2) of
        (Int, Int) -> return Bool
        (Double, Double) -> return Bool
        (Bool, Bool) -> return Bool
        _ -> errBadArgs op [[Double, Double], [Int, Int], [Bool, Bool]] [t1, t2]
    unBoolOp op e = do
      t1 <- inferExpr vl ft e
      case t1 of
        Bool -> return Bool
        _    -> errBadArgs op [[Bool]] [t1]
    unNumOp op e = do
      t1 <- inferExpr vl ft e
      case t1 of
        Int    -> return Int
        Double -> return Double
        _      -> errBadArgs op [[Double], [Int]] [t1]
    binNumOp op e1 e2 = do
      t1 <- inferExpr vl ft e1
      t2 <- inferExpr vl ft e2
      case (t1, t2) of
        (Int, Int) -> return Int
        (Double, Double)
          | isOverloaded op -> return Double
        _ -> errBadArgs (Ident $ show op) [[Double, Double], [Int, Int]] [t1, t2]

-- | Tells whether an operator is overloaded or not.
isOverloaded :: Either AddOp MulOp -> Bool
isOverloaded x = case x of
  Right Mod -> False
  _         -> True
