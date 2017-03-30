{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Javalette.Typechecker where

import           Control.Monad
import           Control.Monad.Except
import           Control.Monad.Extra
import           Data.Map                       (Map)
import qualified Data.Map                       as M
import           Javalette.Common
import           Javalette.Grammar.AbsJavalette

data Error =
  Internal String
 | FunNotDef Ident
 | DupFunDef Ident
 | DupVarDef Ident
 | VarNotDef Ident
 | MainNotDef
 | WrongType Type Expr Type -- expected expr found

type VarTable = Map Ident (Level, Type)
type VarLookup = Ident -> Maybe Type
type TypeSignature = ([Type], Type)
type FunTable = Map Ident TypeSignature
type Level = Int

predefinedFunTable :: FunTable
predefinedFunTable = M.fromList [
  (Ident "printInt", ([Int], Void))
  , (Ident "printDouble", ([Double], Void))
  , (Ident "readInt", ([], Int))
  , (Ident "readDouble", ([], Double))
  ]

insertLookup :: Ord k => k -> a -> Map k a -> (Maybe a, Map k a)
insertLookup = M.insertLookupWithKey (\_ a _ -> a)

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

-- errBadArgs :: Ident -> [[Type]] -> [Type] -> Err a
-- errBadArgs (Ident fun) expected given = Bad $ unlines [
--   "Incorrect argument types for function " ++ fun
--   , "Expected: " ++ show expected
--   , "Given: " ++ show given]

errWrongType :: MonadError Error m => Type -> Expr -> Type -> m a
errWrongType expected e found = throwError (WrongType expected e found)

argType :: Arg -> Type
argType (Argument t _) = t

buildFunTable :: MonadError Error m => Prog -> m FunTable
buildFunTable (Program ds) = foldM addDef predefinedFunTable ds
  where
    addDef t (FnDef ty name args _) =
      case insertLookup name signature t of
        (Nothing, t') -> return t'
        _             -> errDupFunDef name
      where
        signature = (map argType args, ty)

addVar :: MonadError Error m => Level -> VarTable -> Ident -> Type -> m VarTable
addVar lvl vt var t = case M.lookup var vt of
  Nothing -> insertVar
  Just (lvl', _)-> if lvl' == lvl
    then errDupVarDef var
    else insertVar
  where
    insertVar = return $ M.insert var (lvl, t) vt

varLookup :: VarTable -> VarLookup
varLookup vt var = snd <$> M.lookup var vt

checkProgram :: MonadError Error m => Prog -> m ()
checkProgram p@(Program ds) = do
  ft <- buildFunTable p
  checkMain ft
  mapM_ (checkDef ft) ds

checkMain :: MonadError Error m => FunTable -> m ()
checkMain ft = case M.lookup mainFun ft of
  Just ([], Int) -> return ()
  _              -> errMainNotDef
  where mainFun = Ident "main"

checkDef :: forall m. MonadError Error m => FunTable -> TopDef -> m ()
checkDef ft (FnDef ret _ args (Block s)) = do
  targs <- foldM addArg M.empty args
  void $ foldM (checkStmt ret ft) targs s
    where
      addArg :: VarTable -> Arg -> m VarTable
      addArg vt (Argument t var) = addVar 0 vt var t

checkStmt :: forall m. MonadError Error m => Type -> FunTable -> VarTable -> Stmt -> m VarTable
checkStmt ret ft = go 0
  where
    go :: Level -> VarTable -> Stmt -> m VarTable
    go lvl vt s =
      case s of
        SExp e -> tcExp e >> return vt
        -- SDecls t vars -> foldM (\vtac var -> addVar lvl vtac var t) vt vars
        -- SInit t var e -> do
        --   te <- tcExp e
        --   if te == t then addVar lvl vt var t else errWrongType t e te
        -- SReturn e -> do
        --   r <- tcExp e
        --   if r == ret then return vt else errWrongType ret e r
        -- SWhile s1 b -> do
        --   c <- tcExp s1
        --   if c == Type_bool
        --     then go (lvl + 1) vt b >> return vt
        --     else errWrongType Type_bool s1 c
        -- SBlock b -> foldM_ (go (lvl + 1)) vt b >> return vt
        -- SIfElse e s1 s2 -> do
        --   c <- tcExp e
        --   if c == Type_bool
        --     then go lvl vt s1 >> go lvl vt s2 >> return vt
        --     else errWrongType Type_bool e c
        _      -> undefined
      where
        tcExp = inferExpr (varLookup vt) ft

checkExpr :: MonadError Error m => VarLookup -> FunTable -> Expr -> Type -> m ()
checkExpr vl ft e expected = do
  t <- inferExpr vl ft e
  unless (t == expected) (errWrongType expected e t)

inferExpr :: MonadError Error m => VarLookup -> FunTable -> Expr -> m Type
inferExpr vl ft e' = case e' of
  ELitTrue -> return Bool
  ELitFalse -> return Bool
  ELitInt _ -> return Int
--   (EDouble _) -> return Type_double
--   (EId var) -> withVarType var return
--   (EApp f e2) -> case M.lookup f ft of
--     Just (fargs, ret) -> do
--       t2 <- mapM (inferExpr vl ft) e2
--       if t2 == fargs
--         then return ret
--         else errBadArgs f [fargs] t2
--     _ -> errFunNotDef f
--   (EPostIncr var) -> withVarType var (\t -> inferExpr vl ft (desugarIncr t var))
--   (EPostDecr var) -> withVarType var (\t -> inferExpr vl ft (desugarDecr t var))
--   (EPreIncr var) -> withVarType var (\t -> inferExpr vl ft (desugarIncr t var))
--   (EPreDecr var) -> withVarType var (\t -> inferExpr vl ft (desugarDecr t var))
--   (ETimes e1 e2) -> binNumOp (Ident "(*)") e1 e2
--   (EDiv e1 e2) -> binNumOp (Ident "(/)") e1 e2
--   (EPlus e1 e2) -> binNumOp (Ident "(+)") e1 e2
--   (EMinus e1 e2) -> binNumOp (Ident "(-)") e1 e2
--   (ELt e1 e2) -> comp (Ident "(<)") e1 e2
--   (EGt e1 e2) -> comp (Ident "(>)") e1 e2
--   (ELtEq e1 e2) -> comp (Ident "(<=)") e1 e2
--   (EGtEq e1 e2) -> comp (Ident "(>=)") e1 e2
--   (EEq e1 e2) -> comp (Ident "(==)") e1 e2
--   (ENEq e1 e2) -> comp (Ident "(!=)") e1 e2
--   (EAnd e1 e2) -> binBoolOp (Ident "(&&)") e1 e2
--   (EOr e1 e2) -> binBoolOp (Ident "(||)") e1 e2
--   (EAss var e) -> withVarType var $ \t -> inferExpr vl ft e >>=
--                         \te -> if te == t
--                         then return t else errWrongType t e te
  _ -> undefined
--   where
--     withVarType :: Ident -> (Type -> Err a) -> Err a
--     withVarType var f = case vl var of
--       Just t -> f t
--       _ -> errVarNotDef var
--     oneOfType Type_double = EDouble 1
--     oneOfType _ = EInt 1
--     desugarIncr ty var = EAss var (EPlus (EId var) (oneOfType ty))
--     desugarDecr ty var = EAss var (EMinus (EId var) (oneOfType ty))
--     binBoolOp op e1 e2 = do
--       t1 <- inferExpr vl ft e1
--       t2 <- inferExpr vl ft e2
--       case (t1, t2) of
--         (Type_bool, Type_bool) -> return Type_bool
--         _ -> errBadArgs op [[Type_bool, Type_bool]] [t1, t2]
--     comp op e1 e2 = do
--       t1 <- inferExpr vl ft e1
--       t2 <- inferExpr vl ft e2
--       case (t1, t2) of
--         (Int, Int) -> return Type_bool
--         (Type_double, Type_double) -> return Type_bool
--         _ -> errBadArgs op [[Type_double, Type_double], [Int, Int]] [t1, t2]
--     binNumOp op e1 e2 = do
--       t1 <- inferExpr vl ft e1
--       t2 <- inferExpr vl ft e2
--       case (t1, t2) of
--         (Int, Int) -> return Int
--         (Type_double, Type_double) -> return Type_double
--         _ -> errBadArgs op [[Type_double, Type_double], [Int, Int]] [t1, t2]
