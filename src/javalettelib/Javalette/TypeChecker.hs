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
import           Data.Map                       (Map)
import qualified Data.Map                       as Map
import           Data.Maybe
import           Extra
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
type TypeSignature = (Type, [Type])
type FunTable = Map Ident TypeSignature
type StructTable = Map Ident (Map Ident Type)
type TypedefTable = Map Ident Type
type ClassTable = Map Ident ClassInfo
type Level = Int

-- | static env
data DefsTable = DefsTable {
  _funtable      :: FunTable
  , _structtable :: StructTable
  , _classtable  :: ClassTable
  }

data ClassInfo = ClassInfo {
  _parent    :: Maybe Ident
  , _fields  :: [(Type, Ident)]
  , _methods :: FunTable
  }

data MethodCtx = MethodCtx {
  _class       :: Maybe Ident
  , _defstable :: DefsTable
  }

data ExprCtx = ExprCtx {
  _methodctx   :: MethodCtx
  , _varlookup :: VarLookup
  }

predefinedFunTable :: FunTable
predefinedFunTable = Map.fromList [
  (Ident "printInt", (Void, [Int]))
  , (Ident "printDouble", (Void, [Double]))
  , (Ident "readInt", (Int, []))
  , (Ident "readDouble", (Double, []))
  , (Ident "printString", (Void, [String]))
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

argType :: Arg -> Type
argType (Argument t _) = t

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
  _funtable <- buildFunTable p
  _structtable <- buildStructTable p
  _classtable <- buildClassTable p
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

catDeclItem :: DeclItem -> [(Type, Ident)]
catDeclItem (DeclItem ty idens) = map (ty, ) idens

funSignature :: FnDef -> (Ident, TypeSignature)
funSignature (FunDef ret name args _) = (name, (ret, map argType args))

typeSignature :: FnDef -> TypeSignature
typeSignature = snd . funSignature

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

addVar_ :: (MonadReader MethodCtx m, MonadState VarTable m, MonadError Error m)
  => Type -> Ident -> m ()
addVar_ t0 var = do
  ft <- asks _defstable
  runReaderT (addVar t0 var) ft

-- | Add a variable to the table.
addVar :: (MonadReader DefsTable m, MonadState VarTable m, MonadError Error m)
  => Type -> Ident -> m ()
addVar t0 var = do
  vt@(vt0:_) <- get
  t <- toPointerIfObject t0
  let insertVar (vt0:vt) = put $ Map.insert var t vt0 : vt
      insertVar _        = error "empty VarTable stack"
  case Map.lookup var vt0 of
    Nothing -> insertVar vt
    Just _  -> errDupVarDef var

isClass :: MonadReader DefsTable m => Ident -> m Bool
isClass cl = Map.member cl <$> asks _classtable

toPointerIfObject :: MonadReader DefsTable m => Type -> m Type
toPointerIfObject ty = case ty of
    CustomTy cl -> ifM (isClass cl) (return (Pointer ty)) (return ty)
    _ -> return ty

-- | Create a function lookup from a table.
varLookup :: MonadState VarTable m => m VarLookup
varLookup = do
  vt <- get
  return (`lookupMaps` vt)

-- | Checks that a program is type-correct.
checkProgram :: MonadError Error m => Program -> m ()
checkProgram p0 = do
  p1@(Prog ds) <- preprocess p0
  ft1 <- buildDefsTable p1
  flip runReaderT ft1 $ do
    checkMainExists
    mapM_ checkTopFunDef ds
    mapM_ checkClassDef ds

preprocess :: MonadError Error m => Program -> m Program
preprocess = substAliasProg

substAliasProg :: MonadError Error m => Program -> m Program
substAliasProg p = (`substAlias`p) <$> buildTypedefsTable p

-- | Checks that the main function is defined.
checkMainExists :: (MonadReader DefsTable m, MonadError Error m) => m ()
checkMainExists = do
  ft <- asks _funtable
  case Map.lookup mainFun ft of
    Just (Int, []) -> return ()
    _              -> errMainNotDef
  where mainFun = Ident "main"


checkTopFunDef :: (MonadReader DefsTable m, MonadError Error m) => TopDef -> m ()
checkTopFunDef tdef = do
  funt <- ask
  let methodctx = MethodCtx {
        _class = Nothing
        , _defstable = funt
        }
  case tdef of
    TopFunDef def -> runReaderT (checkFunDef def) methodctx
    _             -> return ()

-- | Checks that a definition is type-correct.
checkFunDef :: forall m. (MonadReader MethodCtx m, MonadError Error m)
  => FnDef -> m ()
checkFunDef = checkFunDef' []

checkFunDef' :: forall m. (MonadReader MethodCtx m, MonadError Error m)
  => [(Type, Ident)] -> FnDef -> m ()
checkFunDef' inivars (FunDef ret fun args (Block s)) = do
    void $ flip runStateT [mempty] $ do
      mapM_ (uncurry addVar_) inivars
      withNewLevel $ do
        mapM_ addArg args
        checkStmts ret s
    unless (ret == Void) (checkReachRet fun s)
      where
        addArg (Argument t var) = addVar_ t var


-- | Checks that a sequence of statements are type-correct.
checkStmts :: (MonadState VarTable m, MonadReader MethodCtx m, MonadError Error m)
  => Type -> [Stmt] -> m ()
checkStmts ret = mapM_ (checkStmt ret)

checkClassDef :: forall m. (MonadReader DefsTable m, MonadError Error m) => TopDef -> m ()
checkClassDef (ClassDef nm items) = do
  defs <- ask
  let ctx = MethodCtx { _class = Just name, _defstable = defs }
      fields = fromMaybe (error "internal: class not found")
        (_fields <$> Map.lookup name (_classtable defs))
  flip runReaderT ctx $ mapM_ (checkFunDef' fields) methods
  where
    methods = [ m | ClassMethod m <- items ]
    name = case nm of
      Parent a _ -> a
      NoParent a -> a
checkClassDef _ = return ()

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
  ELitTrue  -> Just True
  ELitFalse -> Just False
  _         -> Nothing

-- | Checks that a statement is type-correct.
checkStmt :: forall m. (MonadState VarTable m, MonadReader MethodCtx m, MonadError Error m)
  => Type -> Stmt -> m ()
checkStmt ret stmt = void $ go stmt
  where
    go :: Stmt -> m ()
    go s =
      case s of
        Empty -> return ()
        SExp e -> chkExpr Void e
        BStmt (Block b) -> gos1 b
        Decl ty itms -> mapM_ checkItem itms
          where checkItem itm =
                  case itm of
                    NoInit var -> addVar_ ty var
                    Init var e -> do
                      chkExpr ty e
                      addVar_ ty var
        Ass var e -> do
          vl <- varLookup
          structs <- asks (_structtable . _defstable)
          ty <- lookupLhsType structs vl var
          chkExpr ty e
        VReturn
          | ret == Void -> return ()
          | otherwise -> errVoidRet
        Return e -> chkExpr ret e
        Cond c b -> do
          checkCond c
          go1 b
        CondElse c s1 s2 -> do
          checkCond c
          go1 s1
          go1 s2
        While c b -> do
          checkCond c
          go1 b
        Incr var -> do
          vl <- varLookup
          typ <- lookupVarType vl var
          go (desugarIncr typ var)
        Decr var -> do
          vl <- varLookup
          typ <- lookupVarType vl var
          go (desugarDecr typ var)
        SIter t var arr s1 -> do
          checkExp (Array t) arr
          withNewLevel (addVar_ t var >> checkStmt ret s1)
      where
        getExprEnv = do
          vl <- varLookup
          ft <- ask
          return (ExprCtx ft vl)
        checkCond = chkExpr Bool
        chkExpr :: Type -> Expr -> m ()
        chkExpr ty e = do
          env <- getExprEnv
          runReaderT (checkExpr ty e) env
        checkExp t e = getExprEnv >>= runReaderT (checkExpr t e)
        infExp e = getExprEnv >>= runReaderT (inferExpr e)
        oneOfType typ =
          case typ of
            Double -> ELitDouble 1
            Int    -> ELitInt 1
            _      -> error $ show typ ++ " is not a numeric type"
        desugarIncr ty var = Ass (LhsIdent var) (EAdd (EVar var) Plus (oneOfType ty))
        desugarDecr ty var = Ass (LhsIdent var) (EAdd (EVar var) Minus (oneOfType ty))
        go1 = withNewLevel . go
        gos1 = withNewLevel . mapM_ go

withNewLevel :: MonadState VarTable m => m a -> m a
withNewLevel ma = pushLevel >> ma <* popLevel
  where
    pushLevel, popLevel :: MonadState VarTable m => m ()
    pushLevel = modify (mempty:)
    popLevel = modify tail

-- | Checks that an expression is type-correct and it has the given type.
checkExpr :: (MonadReader ExprCtx m, MonadError Error m) => Type -> Expr -> m ()
checkExpr texpected e = do
  t <- inferExpr e
  unlessM (texpected >== t) (errWrongTypeExpect texpected e t)

-- | Lookup the type of a variable.
lookupVarType :: MonadError Error m => VarLookup -> Ident -> m Type
lookupVarType vl var = maybe (errVarNotDef var) return (vl var)

-- | Substitutes typedef aliases with their real type.
substAlias :: TypedefTable -> Program -> Program
substAlias tbl (Prog ds) = Prog (map godef ds)
  where
    godef d = case d of
      TypeDef{}            -> d
      TopFunDef fn         -> TopFunDef (gofundef fn)
      StructDef name items -> StructDef name (map goditem items)
      ClassDef name items  -> ClassDef name (map gocitem items)
    gocitem :: ClassItem -> ClassItem
    gocitem i = case i of
      ClassField d   -> ClassField (goditem d)
      ClassMethod fn -> ClassMethod (gofundef fn)
    gofundef (FunDef t name args blk) = FunDef (got t) name (map goarg args) (goblk blk)
    goditem :: DeclItem -> DeclItem
    goditem (DeclItem ty idents) = DeclItem (got ty) idents
    goblk :: Blk -> Blk
    goblk (Block ss) = Block (map gostm ss)
    goarg :: Arg -> Arg
    goarg (Argument t i) = Argument (got t) i
    goitem :: Item -> Item
    goitem i = case i of
      Init v e -> Init v (goexp e)
      NoInit{} -> i
    gostm :: Stmt -> Stmt
    gostm s = case s of
      Decl ty items  -> Decl (got ty) (map goitem items)
      SIter ty i e s -> SIter (got ty) i (goexp e) (gostm s)
      BStmt blk      -> BStmt (goblk blk)
      Cond e s       -> Cond (goexp e) (gostm s)
      CondElse e a b -> CondElse (goexp e) (gostm a) (gostm b)
      While e s      -> While (goexp e) (gostm s)
      Ass lhs e      -> Ass lhs (goexp e)
      Return e       -> Return (goexp e)
      SExp e         -> SExp (goexp e)
      Empty          -> s
      Incr{}         -> s
      Decr{}         -> s
      VReturn        -> s
    goexp = transform f
      where f (ENullPtr ty) = ENullPtr (got ty)
            f x             = x
    got :: Type -> Type
    got ty@(CustomTy iden) = fromMaybe ty (Map.lookup iden tbl)
    got ty                 = ty

lookupLhsType :: MonadError Error m => StructTable -> VarLookup -> Lhs -> m Type
lookupLhsType structs vl lhs = case lhs of
  LhsIdent var     -> lookupVarType vl var
  LhsArray var ixs -> lookupIxArrayType vl var ixs
  LhsPtr var field -> do
    varty <- lookupLhsType structs vl (LhsIdent var)
    case varty of
      Pointer (CustomTy struct) -> lookupFieldType structs struct field
      t                         -> errNoPointer Nothing t

lookupIxArrayType :: (MonadError Error m) => VarLookup -> Ident -> [a] -> m Type
lookupIxArrayType vl var ixs = do
  t <- lookupVarType vl var
  let it = iteratekM (length ixs) unArrayType t
  maybe (errGeneric "wrong too many indices") return it

lookupFieldType :: MonadError Error m => StructTable -> Ident -> Ident -> m Type
lookupFieldType tbl struct field = do
  s <- (lookupStruct tbl) struct
  fromMaybe (errFieldNotDef field) (return <$> Map.lookup field s)

lookupStruct :: MonadError Error m => StructTable -> Ident -> m (Map Ident Type)
lookupStruct t struct =
  fromMaybe (errStructNotDef struct) (return <$> Map.lookup struct t)

arrayElementType :: Type -> Int -> Maybe Type
arrayElementType tyarr dims = iteratekM dims unArrayType tyarr

-- | Infer the type of an expression.
inferExpr :: forall m. (MonadReader ExprCtx m, MonadError Error m) => Expr -> m Type
inferExpr e' = case e' of
  ELitTrue     -> return Bool
  ELitFalse    -> return Bool
  ELitInt _    -> return Int
  ELitDouble _ -> return Double
  EString _ -> return String
  ENullPtr ty -> case ty of
    Pointer{} -> return ty
    _         -> errNoPointer (Just e') ty
  ENew ty -> return (Pointer ty)
  EVar var -> do
    vl <- asks _varlookup
    lookupVarType vl var
  EApp f e2 -> do
    ft <- asks (_funtable . _defstable . _methodctx)
    (ret, fargs) <- lookupFunction ft f
    t2 <- mapM inferExpr e2
    if t2 == fargs
      then return ret
      else errBadArgs f [fargs] t2
  EMul e1 op e2 -> binNumOp (Right op) e1 e2
  EAdd e1 op e2 -> binNumOp (Left op) e1 e2
  Neg e -> unNumOp (Ident "neg") e
  Not e -> unBoolOp (Ident "not") e
  ERel e1 rel e2 -> binRel (Ident (show rel)) e1 e2
  EAnd e1 e2 -> binBoolOp (Ident "(&&)") e1 e2
  EOr e1 e2 -> binBoolOp (Ident "(||)") e1 e2
  EField a f ->
    case f of
      (Ident "length") -> do
        ta <- inferExpr a
        if isArrayType ta
          then return Int
          else errNoArray a
      _ -> errGeneric $ "wrong field " ++ show f
  EArrInit t (map unArrayIx -> dims) -> do
    when (isArrayType t) (errGeneric "expected non-array type")
    mapM_ (checkExpr Int) dims
    return $ iteratek (length dims) Array t
  EArrIx e (map unArrayIx -> eixs) -> do
    te <- inferExpr e
    mapM_ (checkExpr Int) eixs
    maybe (errGeneric "too many indices") return (arrayElementType te (length eixs))
  EDeref e field -> do
    te <- inferExpr e
    structs <- asks (_structtable . _defstable . _methodctx)
    case te of
      Pointer (CustomTy structName) -> lookupFieldType structs structName field
      _ -> errWrongType e' "The type of the expression should be a pointer to a struct"
  EMethodCall callee fun eargs -> case callee of
    ESelf -> error "to be implemented"
    _ -> do
      obj <- inferExpr callee
      case obj of
        Pointer (CustomTy className) -> do
          args <- mapM inferExpr eargs
          classTable <- asks (_classtable . _defstable . _methodctx)
          fst <$> lookupClassMethod classTable className fun
        _ -> errGeneric $ "expected a reference to an object: " ++ show e'
  ESelf -> errGeneric "invalid use of self"
  where
    binBoolOp op e1 e2 = do
      t1 <- inferExpr e1
      t2 <- inferExpr e2
      case (t1, t2) of
        (Bool, Bool) -> return Bool
        _            -> errBadArgs op [[Bool, Bool]] [t1, t2]
    binRel op e1 e2 = do
      t1 <- inferExpr e1
      t2 <- inferExpr e2
      case (t1, t2) of
        (Int, Int) -> return Bool
        (Double, Double) -> return Bool
        (Bool, Bool) -> return Bool
        (Pointer _, Pointer _) -> return Bool -- TODO: only for Eq and NEq
        _ -> errBadArgs op [[Double, Double], [Int, Int], [Bool, Bool]] [t1, t2]
    unBoolOp op e = do
      t1 <- inferExpr e
      case t1 of
        Bool -> return Bool
        _    -> errBadArgs op [[Bool]] [t1]
    unNumOp op e = do
      t1 <- inferExpr e
      case t1 of
        Int    -> return Int
        Double -> return Double
        _      -> errBadArgs op [[Double], [Int]] [t1]
    binNumOp op e1 e2 = do
      t1 <- inferExpr e1
      t2 <- inferExpr e2
      case (t1, t2) of
        (Int, Int) -> return Int
        (Double, Double)
          | isOverloaded op -> return Double
        _ -> errBadArgs (Ident $ show op) [[Double, Double], [Int, Int]] [t1, t2]

lookupClassMethod :: MonadError Error m =>
  ClassTable -> Ident -> Ident -> m TypeSignature
lookupClassMethod t cl meth = case Map.lookup cl t of
  Just ClassInfo{..} -> case Map.lookup meth _methods of
    Just sig -> return sig
    _ -> case _parent of
      Just p -> lookupClassMethod t p meth
      _      -> errGeneric $ "Method not defined: " ++ show meth
  _ -> errGeneric $ "Class not defined: " ++ show cl

-- | Returns True when a >= b (i.e. a is equal to or is a superclass of b)
(>==) :: MonadReader ExprCtx m => Type -> Type -> m Bool
a >== b
  | a == b = return True
  | Pointer (CustomTy ra) <- a
  , Pointer (CustomTy rb) <- b = error "tbi: assignablefrom"
  | otherwise = return False

assignableFrom :: MonadReader ExprCtx m => Type -> Type -> m Bool
assignableFrom = (>==)

lookupFunction :: MonadError Error m => Map Ident a -> Ident -> m a
lookupFunction ft f =
  case Map.lookup f ft of
    Just sig -> return sig
    _        -> errFunNotDef f

-- | Tells whether an operator is overloaded or not.
isOverloaded :: Either AddOp MulOp -> Bool
isOverloaded x = case x of
  Right Mod -> False
  _         -> True

isArrayType :: Type -> Bool
isArrayType = isJust . unArrayType

unArrayIx :: ArrayIx -> Expr
unArrayIx (ArrIx e) = e

unArrayType :: Type -> Maybe Type
unArrayType (Array t) = Just t
unArrayType _         = Nothing

unIdent :: Ident -> String
unIdent (Ident s) = s
