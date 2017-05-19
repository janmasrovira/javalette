{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE ViewPatterns        #-}
module Javalette.TypeChecker where

import           Control.Monad
import           Control.Monad.Except
import           Control.Monad.Extra
import           Control.Monad.Reader
import           Control.Monad.State
import           Data.Generics.Uniplate.Data
import           Data.List.Extra
import           Data.Map                       (Map)
import qualified Data.Map                       as Map
import           Data.Maybe
import           Data.Set                       (Set)
import qualified Data.Set                       as Set
import           Extra
import           Javalette.Builtin.List
import           Javalette.Common
import           Javalette.Grammar.AbsJavalette

data Error =
  Internal String
 | FunNotDef Ident
 | DupFunDef Ident
 | DupVarDef Ident
 | VarNotDef Ident
 | MainNotDef
 | WrongTypeExpect Type Expr Type -- expected expr found
 | WrongType Expr String
 | VoidRet
 | WrongArgs Ident [[Type]] [Type]
 | MissingReturn Ident
 | ExpectedArray Expr
 | ExpectedPointerTy (Maybe Expr) Type
 | DupTypedef Ident
 | DupField Ident
 | DupStructDef Ident
 | GenericError String
 | FieldNotDef Ident
 | StructNotDef Ident
 deriving (Show)

type VarTable = [Map Ident Type]
type VarLookup = Ident -> Maybe Type
type FunTable = Map Ident TypeSignature
type StructTable = Map Ident (Map Ident Type)
type TypedefTable = Map Ident Type
type ClassTable = Map Ident ClassInfo
type Level = Int

newtype CheckedProgram = Checked Program
  deriving (Show)

-- | static env
data DefsTable = DefsTable {
  _funTable      :: FunTable
  , _structTable :: StructTable
  , _classTable  :: ClassTable
  }

data ClassInfo = ClassInfo {
  _parent    :: Maybe Ident
  , _fields  :: [(Type, Ident)]
  , _methods :: FunTable
  }

data MethodCtx = MethodCtx {
  _class       :: Maybe Ident
  , _defsTable :: DefsTable
  }

data MethodBodyCtx = MethodBodyCtx {
  _methodCtx :: MethodCtx
  , _retType :: Type
  }

data ExprCtx = ExprCtx {
  _methodBodyCtx :: MethodBodyCtx
  , _varlookup :: VarLookup
  }

newtype TypedExpr = TypedExpr (Type, Expr)

typedExpr :: TypedExpr -> Expr
typedExpr (TypedExpr (t, e)) = ETyExpr t e

predefinedFunTable :: FunTable
predefinedFunTable = Map.fromList [
  (Ident "printInt", (Void, [Int]))
  , (Ident "printInt_", (Void, [Int]))
  , (Ident "printDouble", (Void, [Double]))
  , (Ident "printDouble_", (Void, [Double]))
  , (Ident "printString", (Void, [String]))
  , (Ident "printString_", (Void, [String]))
  , (Ident "readInt", (Int, []))
  , (Ident "readDouble", (Double, []))
  ]

errDupFunDef :: MonadError Error m => Ident -> m a
errDupFunDef = throwError . DupFunDef

errDupField :: MonadError Error m => Ident -> m a
errDupField = throwError . DupField

errDupStructDef :: MonadError Error m => Ident -> m a
errDupStructDef = throwError . DupStructDef

errDupTypedef :: MonadError Error m => Ident -> m a
errDupTypedef = throwError . DupTypedef

errDupVarDef :: MonadError Error m => Ident -> m a
errDupVarDef = throwError . DupVarDef

errFunNotDef :: MonadError Error m => Ident -> m a
errFunNotDef = throwError . FunNotDef

errStructNotDef :: MonadError Error m => Ident -> m a
errStructNotDef = throwError . StructNotDef

errFieldNotDef :: MonadError Error m => Ident -> m a
errFieldNotDef = throwError . FieldNotDef

errMainNotDef :: MonadError Error m => m a
errMainNotDef = throwError MainNotDef

errVarNotDef :: MonadError Error m => Ident -> m a
errVarNotDef = throwError . VarNotDef

errBadArgs :: MonadError Error m => Ident -> [[Type]] -> [Type] -> m a
errBadArgs fun expected given =
  throwError (WrongArgs fun expected given)

errWrongTypeExpect :: MonadError Error m => Type -> Expr -> Type -> m a
errWrongTypeExpect expected e found = throwError (WrongTypeExpect expected e found)

errWrongType :: MonadError Error m => Expr -> String -> m a
errWrongType expr msg = throwError (WrongType expr msg)

errNoArray :: MonadError Error m => Expr -> m a
errNoArray = throwError . ExpectedArray

errNoPointer :: MonadError Error m => (Maybe Expr) -> Type -> m a
errNoPointer e = throwError . ExpectedPointerTy e

errVoidRet :: MonadError Error m => m a
errVoidRet = throwError VoidRet

errMissingRet :: MonadError Error m => Ident -> m a
errMissingRet = throwError . MissingReturn

errGeneric :: MonadError Error m => String -> m a
errGeneric = throwError . GenericError

-- | Scans the types of all definitions.
buildFunTable :: forall m. MonadError Error m => Program -> m FunTable
buildFunTable (Prog ds) = foldM addDef predefinedFunTable ds
  where
    addDef tbl def =
      case def of
        TopFunDef fdef@(FunDef _ name _ _) ->
          case insertLookup name signature tbl of
            (Nothing, t') -> return t'
            _             -> errDupFunDef name
          where
            signature = typeSignature fdef
        _ -> return tbl

buildDefsTable :: MonadError Error m => Program -> m DefsTable
buildDefsTable p = do
  _funTable <- buildFunTable p
  _structTable <- buildStructTable p
  _classTable <- buildClassTable p
  return DefsTable{..}

buildClassTable :: forall m. MonadError Error m => Program -> m ClassTable
buildClassTable (Prog ds) = foldM addClass mempty ds
  where
    addClass tbl (ClassDef namep citems) =
      case insertLookup name clinfo tbl of
        (Nothing, t') -> return t'
        _             -> errDupClass
      where
        clinfo = ClassInfo {..}
        _fields = concatMap catDeclItem [ di | ClassField di <- citems ]
        _methods = Map.fromList [ funSignature d | ClassMethod d <- citems ]
        errDupClass = errGeneric $ "Duplicate class definition " ++ show name
        (name, _parent) = case namep of
          Parent a b -> (a, Just b)
          NoParent a -> (a, Nothing)
    addClass tbl _ = return tbl

buildStructTable :: forall m. MonadError Error m => Program -> m StructTable
buildStructTable (Prog ds) = foldM addStruct mempty ds
  where
    addStruct tbl (StructDef name items) = do
      when (name `Map.member` tbl) (errDupStructDef name)
      structInfo <- foldM addItem mempty items
      return $ Map.insert name structInfo tbl
        where
          addItem t (DeclItem ty idents) = foldM (addField ty) t idents
          addField :: Type -> Map Ident Type -> Ident -> m (Map Ident Type)
          addField ty t ident =
            case insertLookup ident ty t of
              (Nothing, t') -> return t'
              _             -> errDupField ident
    addStruct tbl _ = return tbl

-- TODO: add support for transitive typedefs.
buildTypedefsTable :: MonadError Error m => Program -> m (Map Ident Type)
buildTypedefsTable (Prog ds) = foldM addTypedef mempty ds
  where
    addTypedef tbl def =
      case def of
        TypeDef realty alias -> do
          when (alias == realty) (errGeneric "typedef loop")
          case insertLookup alias (Pointer (CustomTy realty)) tbl of
            (Nothing, t') -> return t'
            _             -> errGeneric "duplicated alias definition"
        _ -> return tbl

addVar_mtd :: (MonadReader MethodBodyCtx m, MonadState VarTable m, MonadError Error m)
  => Type -> Ident -> m ()
addVar_mtd t0 var = do
  ft <- asks (_defsTable . _methodCtx)
  runReaderT (addVar t0 var) ft


addVar_expr :: (MonadState VarTable m, MonadReader ExprCtx m, MonadError Error m)
  => Type -> Ident -> m ()
addVar_expr t0 var = do
  c <- asks (_defsTable . _methodCtx . _methodBodyCtx)
  runReaderT (addVar t0 var) c

-- | Add a variable to the table.
addVar :: (MonadReader DefsTable m, MonadState VarTable m, MonadError Error m)
  => Type -> Ident -> m ()
addVar t var = do
  vt@(vt0:_) <- get
  let insertVar (vt0:vt) = put $ Map.insert var t vt0 : vt
      insertVar _        = error "empty VarTable stack"
  case Map.lookup var vt0 of
    Nothing -> insertVar vt
    Just _  -> errDupVarDef var

isClass :: MonadReader DefsTable m => Ident -> m Bool
isClass cl = Map.member cl <$> asks _classTable

-- | Create a function lookup from a table.
varLookup :: MonadState VarTable m => m VarLookup
varLookup = do
  vt <- get
  return (`lookupMaps` vt)

-- | Checks that a program is type-correct.
checkProgram :: MonadError Error m => Program -> m (DefsTable, CheckedProgram)
checkProgram p0 = do
  p1@(Prog ds) <- preprocess (builtinListsTransform p0)
  ft1 <- buildDefsTable p1
  flip runReaderT ft1 $ do
    checkMainExists
    cds <- mapM checkTopDef ds
    -- TODO: append polymorphic classes, build defstable again.
    return (ft1, Checked (Prog cds))

checkTopDef :: (MonadReader DefsTable m, MonadError Error m) => TopDef -> m TopDef
checkTopDef def = case def of
  TopFunDef{} -> checkTopFunDef def
  ClassDef{}  -> checkClassDef def
  StructDef{} -> return def
  TypeDef{}   -> return def

preprocess :: MonadError Error m => Program -> m Program
preprocess = substAliasProg >=> subsObjTypesToPointersProg

substAliasProg :: MonadError Error m => Program -> m Program
substAliasProg p = (`substAlias`p) <$> buildTypedefsTable p

subsObjTypesToPointersProg :: MonadError Error f => Program -> f Program
subsObjTypesToPointersProg p = (`substObjTypesToPointers`p) <$> buildClassTable p

-- | Checks that the main function is defined.
checkMainExists :: (MonadReader DefsTable m, MonadError Error m) => m ()
checkMainExists = do
  ft <- asks _funTable
  case Map.lookup mainFun ft of
    Just (Int, []) -> return ()
    _              -> errMainNotDef
  where mainFun = Ident "main"


checkTopFunDef :: (MonadReader DefsTable m, MonadError Error m) => TopDef -> m TopDef
checkTopFunDef tdef = do
  funt <- ask
  let methodctx = MethodCtx {
        _class = Nothing
        , _defsTable = funt
        }
  case tdef of
    TopFunDef def -> TopFunDef <$> runReaderT (checkFunDef def) methodctx
    _             -> return tdef

-- | Checks that a definition is type-correct.
checkFunDef :: forall m. (MonadReader MethodCtx m, MonadError Error m)
  => FnDef -> m FnDef
checkFunDef = checkFunDef' []

checkFunDef' :: forall m. (MonadReader MethodCtx m, MonadError Error m)
  => [(Type, Ident)] -> FnDef -> m FnDef
checkFunDef' inivars (FunDef ret fun args (Block s)) = do
  methodctx <- ask
  let bodyctx = MethodBodyCtx methodctx ret
  cs <- flip evalStateT [mempty] $ flip runReaderT bodyctx $ do
      mapM_ (uncurry addVar_mtd) inivars
      withNewLevel $ do
        mapM_ addArg args
        checkStmts s
  unless (ret == Void) (checkReachRet fun s)
  return  (FunDef ret fun args (Block cs))
    where
      addArg (Argument t var) = addVar_mtd t var


-- | Checks that a sequence of statements are type-correct.
checkStmts :: (MonadState VarTable m, MonadReader MethodBodyCtx m, MonadError Error m)
  => [Stmt] -> m [Stmt]
checkStmts = mapM checkStmt

checkClassDef :: forall m. (MonadReader DefsTable m, MonadError Error m) => TopDef -> m TopDef
checkClassDef (ClassDef nm items) = do
  defs <- ask
  let ctx = MethodCtx { _class = Just name, _defsTable = defs }
      fields = fromMaybe (error "internal: class not found")
        (_fields <$> Map.lookup name (_classTable defs))
      chkItem :: ClassItem -> m ClassItem
      chkItem ci = case ci of
        ClassMethod m -> ClassMethod <$> runReaderT (checkFunDef' fields m) ctx
        _ -> return ci
  chkitems <- mapM chkItem items
  return (ClassDef nm chkitems)
  where
    name = case nm of
      Parent a _ -> a
      NoParent a -> a
checkClassDef td = return td

-- | Checks that each branch has a return.
checkReachRet :: forall m. MonadError Error m => Ident -> [Stmt] -> m ()
checkReachRet fun ss = unless (any reachRet ss) (errMissingRet fun)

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
  ELitTrue    -> Just True
  ELitFalse   -> Just False
  ETyExpr _ a -> staticEvalBool a
  _           -> Nothing

-- | Checks that a statement is type-correct.
checkStmt :: forall m. (MonadState VarTable m, MonadReader MethodBodyCtx m, MonadError Error m)
  => Stmt -> m Stmt
checkStmt = go
  where
    go :: Stmt -> m Stmt
    go s =
      case s of
        Empty -> return s
        SExp e -> SExp <$> chkExpr Void e
        BStmt (Block b) -> BStmt . Block <$> gos1 b
        Decl ty itms -> Decl ty <$> mapM checkItem itms
          where checkItem itm =
                  case itm of
                    NoInit var -> addVar_mtd ty var >> return itm
                    Init var e -> do
                      ce <- chkExpr ty e
                      addVar_mtd ty var
                      return $ Init var ce
        Ass var e -> do
          vl <- varLookup
          structs <- asks (_structTable . _defsTable . _methodCtx)
          ty <- lookupLhsType structs vl var
          Ass var <$> chkExpr ty e
        VReturn -> do
          ret <- asks _retType
          if  ret == Void
            then return s
            else errVoidRet
        Return e -> do
          ret <- asks _retType
          Return <$> chkExpr ret e
        Cond c b -> do
          cc <- checkCond c
          cb <- go1 b
          return $ Cond cc cb
        CondElse c s1 s2 -> do
          cc <- checkCond c
          cs1 <- go1 s1
          cs2 <- go1 s2
          return $ CondElse cc cs1 cs2
        While c b -> do
          cc <- checkCond c
          cb <- go1 b
          return $ While cc cb
        Incr var -> do
          vl <- varLookup
          typ <- lookupVarType vl var
          go (desugarIncr typ var)
        Decr var -> do
          vl <- varLookup
          typ <- lookupVarType vl var
          go (desugarDecr typ var)
        SIter t var arr s1 -> do
          carr <- chkExpr (Array t) arr
          withNewLevel $ do
            addVar_mtd t var
            cs1 <- go s1
            return $ SIter t var arr cs1
      where
        getExprEnv = do
          vl <- varLookup
          ft <- ask
          return (ExprCtx ft vl)
        checkCond = chkExpr Bool
        chkExpr :: Type -> Expr -> m Expr
        chkExpr ty e = do
          env <- getExprEnv
          runReaderT (checkExpr ty e) env
        oneOfType typ =
          case typ of
            Double -> ELitDouble 1
            Int    -> ELitInt 1
            _      -> error $ show typ ++ " is not a numeric type"
        desugarIncr ty var = Ass (LhsIdent var) (EAdd (EVar var) Plus (oneOfType ty))
        desugarDecr ty var = Ass (LhsIdent var) (EAdd (EVar var) Minus (oneOfType ty))
        go1 = withNewLevel . go
        gos1 = withNewLevel . mapM go

withNewLevel :: MonadState VarTable m => m a -> m a
withNewLevel ma = pushLevel >> ma <* popLevel
  where
    pushLevel, popLevel :: MonadState VarTable m => m ()
    pushLevel = modify (mempty:)
    popLevel = modify tail

-- | Casts the expression if necessary
castMaybe :: forall m. (MonadReader ExprCtx m, MonadError Error m) =>
  Type -> TypedExpr -> m TypedExpr
castMaybe tytarget ce@(TypedExpr (ty0, e0)) =
  if ty0 == tytarget
    then return ce
    else do
    unlessM (tytarget >== ty0) (errWrongTypeExpect tytarget e0 ty0)
    return $ cast ce tytarget

cast :: TypedExpr -> Type -> TypedExpr
cast te@(TypedExpr (t0, _)) t1 = TypedExpr (t1, ETyExpr t1 (ETyCast t0 (typedExpr te) t1))

-- | Checks that an expression is type-correct and it has the given type.
checkExpr :: (MonadState VarTable m, MonadReader ExprCtx m, MonadError Error m) => Type -> Expr -> m Expr
checkExpr t e = typedExpr <$> checkExpr_ t e

checkExpr_ :: (MonadState VarTable m, MonadReader ExprCtx m, MonadError Error m) => Type -> Expr -> m TypedExpr
checkExpr_ tytarget = inferExpr_ >=> castMaybe tytarget

-- | Lookup the type of a variable.
lookupVarType :: MonadError Error m => VarLookup -> Ident -> m Type
lookupVarType vl var = maybe (errVarNotDef var) return (vl var)

-- | Substitutes typedef aliases with their real type.
substAlias :: TypedefTable -> Program -> Program
substAlias tbl = transformBi got
  where
    got ty@(CustomTy iden) = fromMaybe ty $ Map.lookup iden tbl
    got ty                 = ty

substObjTypesToPointers :: ClassTable -> Program -> Program
substObjTypesToPointers tbl = transformBi unmarknew . rewriteBi unmarkty . rewriteBi markty . transformBi marknews
  where
    marknews e
      | ENew (CustomTy (Ident i)) <- e = ENew (CustomTy (Ident (newmark ++ i)))
      | otherwise = e
    unmarknew ty
      | CustomTy (Ident i) <- ty, newmark == take (length newmark) i =
          CustomTy (Ident (drop (length newmark) i))
      | otherwise = ty
    markty ty
      | CustomTy iden <- ty, Map.member iden tbl = Just (CustomTy (putmark iden))
      | otherwise = Nothing
    xxx = ":mark:"
    newmark = ":new:"
    putmark (Ident i) = Ident (xxx ++ i)
    unmarkty ty
      | CustomTy (Ident i) <- ty, xxx == take (length xxx) i =
          Just (Pointer (CustomTy (Ident (drop (length xxx) i))))
      | otherwise = Nothing

lookupLhsType :: MonadError Error m => StructTable -> VarLookup -> Lhs -> m Type
lookupLhsType structs vl lhs = case lhs of
  LhsIdent var     -> lookupVarType vl var
  LhsArray var ixs -> lookupIxArrayType vl var ixs
  LhsPtr var field -> do
    varty <- lookupLhsType structs vl (LhsIdent var)
    case varty of
      Pointer (CustomTy struct) -> lookupStructFieldType structs struct field
      t                         -> errNoPointer Nothing t

collectListElemTypes :: CheckedProgram -> Set Type
collectListElemTypes (Checked p) = Set.fromList
  [ tyelem | ETyExpr (List tyelem) _ <- universeBi p ]


lookupIxArrayType :: (MonadError Error m) => VarLookup -> Ident -> [a] -> m Type
lookupIxArrayType vl var ixs = do
  t <- lookupVarType vl var
  let it = iteratekM (length ixs) unArrayType t
  maybe (errGeneric "wrong too many indices") return it

lookupStructFieldType :: MonadError Error m => StructTable -> Ident -> Ident -> m Type
lookupStructFieldType tbl struct field = do
  s <- lookupStruct tbl struct
  fromMaybe (errFieldNotDef field) (return <$> Map.lookup field s)

lookupStruct :: MonadError Error m => StructTable -> Ident -> m (Map Ident Type)
lookupStruct t struct =
  fromMaybe (errStructNotDef struct) (return <$> Map.lookup struct t)

arrayElementType :: Type -> Int -> Maybe Type
arrayElementType tyarr dims = iteratekM dims unArrayType tyarr

-- | Infers and annotates an expression with its type.
inferExpr :: forall m. (MonadState VarTable m, MonadReader ExprCtx m, MonadError Error m) => Expr -> m Expr
inferExpr e' = typedExpr <$> inferExpr_ e'

inferExpr_ :: forall m. (MonadState VarTable m, MonadReader ExprCtx m, MonadError Error m) => Expr -> m TypedExpr
inferExpr_ e' = case e' of
  ELitTrue     -> return (type_ Bool)
  ELitFalse    -> return (type_ Bool)
  ELitInt _    -> return (type_ Int)
  ELitDouble _ -> return (type_ Double)
  EString _ -> return (type_ String)
  ENullPtr ty -> case ty of
    Pointer{} -> return (type_ ty)
    _         -> errNoPointer (Just e') ty
  ENew ty -> return (type_ (Pointer ty))
  EVar var -> do
    vl <- asks _varlookup
    type_ <$> lookupVarType vl var
  EFree eptr -> do
    ce@(TypedExpr (t, e)) <- inferExpr_ eptr
    unless (isPointerType t) (errNoPointer (Just eptr) t)
    return (TypedExpr (Void, EFree (typedExpr ce)))
  EApp f args -> do
    ft <- asks (_funTable . _defsTable . _methodCtx . _methodBodyCtx)
    (ret, tyargs) <- lookupFunction ft f
    unless (length tyargs == length args) (errGeneric "wrong number of arguments")
    cargs <- zipWithM checkExpr tyargs args
    return (TypedExpr (ret, EApp f cargs))
  EMul e1 op e2 -> binNumOp (flip EMul op) (Right op) e1 e2
  EAdd e1 op e2 -> binNumOp (flip EAdd op) (Left op) e1 e2
  Neg e -> unNumOp Neg (Ident "neg") e
  Not e -> unBoolOp Not (Ident "not") e
  ERel e1 rel e2 -> binRel (flip ERel rel) (Ident (show rel)) e1 e2
  EAnd e1 e2 -> binBoolOp EAnd (Ident "(&&)") e1 e2
  EOr e1 e2 -> binBoolOp EOr (Ident "(||)") e1 e2
  EField a f ->
    case f of
      (Ident "length") -> do
        ca@(TypedExpr (ta, _)) <- inferExpr_ a
        if isArrayType ta
          then return (TypedExpr (Int, EField (typedExpr ca) f))
          else errNoArray a
      _ -> errGeneric $ "wrong field " ++ show f
  EArrInit telem (map unArrayIx -> dims) -> do
    when (isArrayType telem) (errGeneric "expected non-array type")
    cdims <- mapM (checkExpr Int) dims
    let ty = iteratek (length dims) Array telem
    return (TypedExpr (ty, EArrInit telem (map ArrIx cdims)))
  EArrIx e (map unArrayIx -> eixs) -> do
    ce@(TypedExpr (te, _)) <- inferExpr_ e
    ixs <- map ArrIx <$> mapM (checkExpr Int) eixs
    retty <- maybe (errGeneric "too many indices") return (arrayElementType te (length eixs))
    return (TypedExpr (retty, EArrIx (typedExpr ce) ixs))
  EDeref e field -> do
    ce@(TypedExpr (te, _)) <- inferExpr_ e
    structs <- asks (_structTable . _defsTable . _methodCtx . _methodBodyCtx)
    case te of
      Pointer (CustomTy structName) -> do
        fiety <- lookupStructFieldType structs structName field
        return (TypedExpr (fiety, EDeref (typedExpr ce) field))
      _ -> errWrongType e' "The type of the expression should be a pointer to a struct"
  EMethodCall callee fun eargs -> do
    ccallee@(TypedExpr (ptrty, _)) <- inferExpr_ callee
    case ptrty of
      Pointer (CustomTy className) -> do
        classTable <- asks (_classTable . _defsTable . _methodCtx . _methodBodyCtx)
        (methodsclass, (retty, tyargs)) <- lookupClassMethod classTable className fun
        unless (length eargs == length tyargs) (errGeneric "wrong number of arguments")
        args <- zipWithM checkExpr tyargs eargs
        let supertype = Pointer (CustomTy methodsclass)
        castedcallee <- castMaybe supertype ccallee
        return (TypedExpr (retty, EMethodCall (typedExpr castedcallee) fun args))
      _ -> errGeneric $ "expected a reference to an object: " ++ show e'
  ESelf -> do
    className <- asks (_class . _methodCtx . _methodBodyCtx)
      >>= maybe (errGeneric "use of self outside of a class") return
    return (type_ (Pointer (CustomTy className)))
  EBlockDecl ty var (Block ss) -> withNewLevel $ do
    addVar_expr ty var
    bodyctx <- asks _methodBodyCtx
    css <- withNewLevel (runReaderT (checkStmts ss) bodyctx )
    return (TypedExpr (ty, EBlockDecl ty var (Block css)))
  EBlock var b -> geblock var b
  EListLit{} -> error $ "sugar node" ++ show e'
  EEnum{} -> error "sugar node"
  EListCompr{} -> error "sugar node"
  ETyExpr{} -> error "internal node"
  ETyCast{} -> error "internal node"
  where
    type_ t = TypedExpr (t, e')
    geblock var (Block ss) = do
      vl <- varLookup
      ty <- lookupVarType vl var
      bodyctx <- asks _methodBodyCtx
      css <- withNewLevel (runReaderT (checkStmts ss) bodyctx )
      return (TypedExpr (ty, EBlock var (Block css)))
    binBoolOp constructor op e1 e2 = do
      c1@(TypedExpr (t1, _)) <- inferExpr_ e1
      c2@(TypedExpr (t2, _)) <- inferExpr_ e2
      case (t1, t2) of
        (Bool, Bool) -> return (TypedExpr (Bool, constructor (typedExpr c1) (typedExpr c2)))
        _            -> errBadArgs op [[Bool, Bool]] [t1, t2]
    binRel constructor op e1 e2 = do
      c1@(TypedExpr (t1, _)) <- inferExpr_ e1
      c2@(TypedExpr (t2, _)) <- inferExpr_ e2
      let res = return (TypedExpr (Bool, constructor (typedExpr c1) (typedExpr c2)))
      case (t1, t2) of
        (Int, Int) -> res
        (Double, Double) -> res
        (Bool, Bool) -> res
        (Pointer _, Pointer _) -> res -- TODO: only for Eq and NEq
        _ -> errBadArgs op [[Double, Double], [Int, Int], [Bool, Bool]] [t1, t2]
    unBoolOp constructor op e = do
      c1@(TypedExpr (t1, _)) <- inferExpr_ e
      let res = return (TypedExpr (Bool, constructor (typedExpr c1)))
      case t1 of
        Bool -> res
        _    -> errBadArgs op [[Bool]] [t1]
    unNumOp constructor op e = do
      c1@(TypedExpr (t1, _)) <- inferExpr_ e
      let res ty = return (TypedExpr (ty, constructor (typedExpr c1)))
      case t1 of
        Int    -> res Int
        Double -> res Double
        _      -> errBadArgs op [[Double], [Int]] [t1]
    binNumOp constructor op e1 e2 = do
      c1@(TypedExpr (t1, _)) <- inferExpr_ e1
      c2@(TypedExpr (t2, _)) <- inferExpr_ e2
      let res ty = return (TypedExpr (ty, constructor (typedExpr c1) (typedExpr c2)))
      case (t1, t2) of
        (Int, Int) -> res Int
        (Double, Double)
          | isOverloaded op -> res Double
        _ -> errBadArgs (Ident $ show op) [[Double, Double], [Int, Int]] [t1, t2]


lookupClassMethod :: MonadError Error m =>
  ClassTable -> Ident -> Ident -> m (Ident, TypeSignature)
lookupClassMethod t cl meth = case Map.lookup cl t of
  Just ClassInfo{..} -> case Map.lookup meth _methods of
    Just sig -> return (cl, sig)
    _ -> case _parent of
      Just parent -> lookupClassMethod t parent meth
      _           -> errGeneric $ "Method not defined: " ++ show meth
  _ -> errGeneric $ "Class not defined: " ++ show cl

-- | Returns True when a >= b (i.e. a is equal to or is a superclass of b)
-- TODO: builtin lists
(>==) :: MonadReader ExprCtx m => Type -> Type -> m Bool
a >== b
  | a == b = return True
  | Pointer (CustomTy ra) <- a
  , Pointer (CustomTy rb) <- b = do
      mparentb <- (Map.lookup rb >=> _parent)
                  <$> asks (_classTable . _defsTable . _methodCtx . _methodBodyCtx)
      case mparentb of
        Just parentb -> a >== Pointer (CustomTy parentb)
        _            -> return False
  | otherwise = return False

assignableFrom :: MonadReader ExprCtx m => Type -> Type -> m Bool
assignableFrom = (>==)

lookupFunction :: MonadError Error m => Map Ident TypeSignature -> Ident -> m TypeSignature
lookupFunction ft f =
  case Map.lookup f ft of
    Just sig -> return sig
    _        -> errFunNotDef f

-- | Tells whether an operator is overloaded or not.
isOverloaded :: Either AddOp MulOp -> Bool
isOverloaded x = case x of
  Right Mod -> False
  _         -> True
