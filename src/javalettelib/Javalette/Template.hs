{-# LANGUAGE FlexibleContexts #-}
module Javalette.Template (expandTemplates) where


import           Control.Monad.Except
import           Control.Monad.Extra
import           Control.Monad.Reader
import           Control.Monad.State
import           Data.Generics.Uniplate.Data
import           Data.Map                       (Map)
import qualified Data.Map                       as Map
import           Data.Maybe
import           Data.Set                       (Set)
import qualified Data.Set                       as Set
import           Extra
import           Javalette.Common
import           Javalette.Error
import           Javalette.Grammar.AbsJavalette


data TEnv = TEnv {
  _defsTable :: DefsTable
  , _tdefsTable :: Map Ident TopDef
  , _templateDeps :: Map Ident (Map Ident (Set [Type]))
  }

newtype KnownType = Known { unKnow :: Type }
  deriving (Show, Eq, Ord)

-- | Expands and removes all the templates in a program.
expandTemplates :: MonadError Error m => Program -> m Program
expandTemplates = undefined


-- Map fun/class/struct (Map fun/class/struct (Set [Type]))
buildTemplateDeps :: Program -> Map Ident (Map Ident (Set [Type]))
buildTemplateDeps p = foldr addInstance mempty . findTemplates <$> buildDefMap p
  where
    findTemplates x = [ (custy, tys) | Template custy tys <- universeBi x ]
    addInstance (i, tys) = Map.insertWith Set.union i (Set.singleton tys)

known :: MonadReader DefsTable m => Type -> m (Maybe KnownType)
known t = do
  k <- isKnown t
  return $ if k then Just (Known t) else Nothing

isKnown :: MonadReader DefsTable m => Type -> m Bool
isKnown t = case t of
  CustomTy t -> isClass t ||^ isStruct t
  Pointer t  -> isKnown t
  Array t    -> isTTKnown t
  List t     -> isTTKnown t
  _          -> return True
  where
    isTTKnown t = case t of
      NoTemplate x  -> isKnown x
      Template i ts -> allM isKnown ts

isClass :: MonadReader DefsTable m => Ident -> m Bool
isClass i = Map.member i <$> asks _classTable

isStruct :: MonadReader DefsTable m => Ident -> m Bool
isStruct i = Map.member i <$> asks _structTable

buildDefMap :: Program -> Map Ident TopDef
buildDefMap (Prog ds) = foldr addTop mempty ds
  where addTop t = Map.insert iden t
          where
            def = case t of
              TemplateDef _ d -> d
              NoTemplateDef d -> d
            iden = case def of
              TypeDef _real alias          -> alias
              TopFunDef (FunDef _ fun _ _) -> fun
              StructDef struct _           -> struct
              ClassDef cl _                -> getClassName cl

templateTypeVars :: (MonadError Error m, MonadReader TEnv m) => Ident -> m [Ident]
templateTypeVars i = do
  td <- fromMaybeM (errTemplate "definition not found") (Map.lookup i <$> asks _tdefsTable)
  case td of
    TemplateDef tvars _ -> return tvars
    _ -> errTemplate "definition is not a template"

expandTrans :: (MonadError Error m, MonadReader TEnv m, MonadState (Map Ident (Set [KnownType])) m)
  => (Ident, [KnownType]) -> m ()
expandTrans (i, ts) = do
  s <- fromMaybe mempty . Map.lookup i <$> get
  if Set.member ts s
    then return ()
    else do
    let s' = Set.insert ts s
    modify (Map.insert i s')
    deps <- asks _templateDeps
    undefined
