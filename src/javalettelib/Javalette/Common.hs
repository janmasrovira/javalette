{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}
{-# LANGUAGE ViewPatterns        #-}
module Javalette.Common where

import           Control.Monad.Except
import           Data.Generics.Uniplate.Data
import           Data.Map                       (Map)
import qualified Data.Map                       as Map
import           Data.Maybe
import           Extra
import           Javalette.Error
import           Javalette.Grammar.AbsJavalette

type TypeSignature = (Type, [Type])
type ClassTable = Map Ident ClassInfo
type StructTable = Map Ident (Map Ident Type)
type TypedefTable = Map Ident Type
type FunTable = Map Ident TypeSignature


data ClassInfo = ClassInfo {
  _parent    :: Maybe Ident
  , _fields  :: [(Type, Ident)]
  , _methods :: FunTable
  }


data DefsTable = DefsTable {
  _funTable      :: FunTable
  , _structTable :: StructTable
  , _classTable  :: ClassTable
  }


unIdent :: Ident -> String
unIdent (Ident i) = i

isArrayType :: Type -> Bool
isArrayType = isJust . unArrayType

unArrayIx :: ArrayIx -> Expr
unArrayIx (ArrIx e) = e

unArrayType :: Type -> Maybe Type
unArrayType (Array (noTemplate -> t)) = Just t
unArrayType _                         = Nothing

argType :: Arg -> Type
argType (Argument (noTemplate -> t) _) = t

catDeclItem :: DeclItem -> [(Type, Ident)]
catDeclItem (DeclItem (noTemplate -> ty) idens) = map (ty, ) idens

funSignature :: FnDef -> (Ident, TypeSignature)
funSignature (FunDef ret name args _) = (name, (ret, map argType args))

typeSignature :: FnDef -> TypeSignature
typeSignature = snd . funSignature

isPointerType :: Type -> Bool
isPointerType = isJust . unPointerType

unPointerType :: Type -> Maybe Type
unPointerType (Pointer t) = Just t
unPointerType _           = Nothing

unTypeTemplate :: TypeTemplate -> (Type, Maybe [Type])
unTypeTemplate (Template n ts) = (CustomTy n, Just ts)
unTypeTemplate (NoTemplate t)  = (t, Nothing)

-- | Supposed to be used after template expansion.
noTemplate :: TypeTemplate -> Type
noTemplate t
  | (ty, Nothing) <- unTypeTemplate t = ty
  | otherwise = error "template found"

noTemplateDef :: TopDef -> IdentDef
noTemplateDef (NoTemplateDef d) = d
noTemplateDef t@TemplateDef{}   = error $ "noTemplateDef " ++ show t

noTemplateDefs :: [TopDef] -> [IdentDef]
noTemplateDefs = map noTemplateDef

methodToFun :: ClassItem -> FnDef
methodToFun (ClassMethod f) = f
methodToFun _               = undefined

funToMethod :: FnDef -> ClassItem
funToMethod = ClassMethod

typeToIdent :: Type -> Ident
typeToIdent = Ident . typeToIdentStr

typeToIdentStr :: Type -> String
typeToIdentStr ty = case ty of
  Int                     -> "int"
  Double                  -> "double"
  CustomTy (Ident i)      -> i
  Bool                    -> "boolean"
  List (noTemplate -> t)  -> "jlist." ++ typeToIdentStr t
  Array (noTemplate -> t) -> "array." ++ typeToIdentStr t
  Pointer t               -> parens (typeToIdentStr t) ++ "*";
  _                       -> error "typetoident"

getClassName :: ClassName -> Ident
getClassName (Parent a _) = a
getClassName (NoParent a) = a

buildClassTable :: forall m. MonadError String m => Program -> m ClassTable
buildClassTable (Prog (noTemplateDefs -> ds)) = foldM addClass mempty ds
  where
    addClass tbl (ClassDef namep citems) =
      case insertLookup name clinfo tbl of
        (Nothing, t') -> return t'
        _             -> errDupClass
      where
        clinfo = ClassInfo {..}
        -- _fields = concatMap catDeclItem [ df | ClassField df <- citems ]
        _fields = concatMap catDeclItem [ DeclItem (NoTemplate ty) names | ClassField ty names <- citems ]
        _methods = Map.fromList [ funSignature d | ClassMethod d <- citems ]
        errDupClass = throwError $ "Duplicate class definition " ++ show name
        (name, _parent) = case namep of
          Parent a b -> (a, Just b)
          NoParent a -> (a, Nothing)
    addClass tbl _ = return tbl

substAliasProg :: MonadError String m => Program -> m Program
substAliasProg p = (`substAlias`p) <$> buildTypedefsTable p

-- | Substitutes typedef aliases with their real type.
substAlias :: TypedefTable -> Program -> Program
substAlias tbl = transformBi got
  where
    got ty@(CustomTy iden) = fromMaybe ty $ Map.lookup iden tbl
    got ty                 = ty


-- TODO: add support for transitive typedefs.
buildTypedefsTable :: MonadError String m => Program -> m (Map Ident Type)
buildTypedefsTable (Prog (noTemplateDefs -> ds)) = foldM addTypedef mempty ds
  where
    addTypedef tbl def =
      case def of
        TypeDef realty alias -> do
          when (alias == realty) (throwError "typedef loop")
          case insertLookup alias (Pointer (CustomTy realty)) tbl of
            (Nothing, t') -> return t'
            _             -> throwError "duplicated alias definition"
        _ -> return tbl

subsObjTypesToPointersProg :: MonadError String f => Program -> f Program
subsObjTypesToPointersProg p = (`substObjTypesToPointers`p) <$> buildClassTable p

substObjTypesToPointers :: ClassTable -> Program -> Program
substObjTypesToPointers tbl = transformBi unmarknew . rewriteBi unmarkty . rewriteBi markty . transformBi marknews
  where
    marknews e
      | ENew (NoTemplate (CustomTy (Ident i))) <- e =
          ENew (NoTemplate (CustomTy (Ident (newmark ++ i))))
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

buildDefsTable :: MonadError Error m => Program -> m DefsTable
buildDefsTable p = do
  _funTable <- buildFunTable p
  _structTable <- buildStructTable p
  _classTable <- exceptCatch errGeneric (buildClassTable p)
  return DefsTable{..}

-- | Scans the types of all definitions.
buildFunTable :: forall m. MonadError Error m => Program -> m FunTable
buildFunTable (Prog (noTemplateDefs -> ds)) = foldM addDef predefinedFunTable ds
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


buildStructTable :: forall m. MonadError Error m => Program -> m StructTable
buildStructTable (Prog (noTemplateDefs -> ds)) = foldM addStruct mempty ds
  where
    addStruct tbl (StructDef name items) = do
      when (name `Map.member` tbl) (errDupStructDef name)
      structInfo <- foldM addItem mempty items
      return $ Map.insert name structInfo tbl
        where
          addItem t (DeclItem (noTemplate -> ty) idents) = foldM (addField ty) t idents
          addField :: Type -> Map Ident Type -> Ident -> m (Map Ident Type)
          addField ty t ident =
            case insertLookup ident ty t of
              (Nothing, t') -> return t'
              _             -> errDupField ident
    addStruct tbl _ = return tbl
