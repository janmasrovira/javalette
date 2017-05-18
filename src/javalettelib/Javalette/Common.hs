{-# LANGUAGE TupleSections #-}
module Javalette.Common where

import Javalette.Grammar.AbsJavalette
import Data.Maybe

type TypeSignature = (Type, [Type])

unIdent :: Ident -> String
unIdent (Ident i) = i

isArrayType :: Type -> Bool
isArrayType = isJust . unArrayType

unArrayIx :: ArrayIx -> Expr
unArrayIx (ArrIx e) = e

unArrayType :: Type -> Maybe Type
unArrayType (Array t) = Just t
unArrayType _         = Nothing

argType :: Arg -> Type
argType (Argument t _) = t

catDeclItem :: DeclItem -> [(Type, Ident)]
catDeclItem (DeclItem ty idens) = map (ty, ) idens

funSignature :: FnDef -> (Ident, TypeSignature)
funSignature (FunDef ret name args _) = (name, (ret, map argType args))

typeSignature :: FnDef -> TypeSignature
typeSignature = snd . funSignature

isPointerType :: Type -> Bool
isPointerType = isJust . unPointerType

unPointerType :: Type -> Maybe Type
unPointerType (Pointer t) = Just t
unPointerType _ = Nothing
