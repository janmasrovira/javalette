module LLVM.IR where

import Extra

data Type =
  IntType Int
  | VoidType
  | DoubleType
  deriving (Show)

data Value =
  Var String
  | Global String
  deriving (Show)

type Label = String
type Argument = (Type, String)

data TopDef =
  DefineDef Type String [Argument] [Instruction]
  | DeclareDef Type String [Argument]
  deriving (Show)

newtype Module = Module [TopDef]
  deriving (Show)

data Instruction =
  RetVoid
  | Ret Type Value
  | BrCond Value Label Label
  | Br Label
  deriving (Show)

ppModule :: Module -> String
ppModule (Module ds) = unlines (map ppTopDef ds)

ppTopDef :: TopDef -> String
ppTopDef td = case td of
  DeclareDef ty fun args -> ppHeader "declare" ty fun args
  DefineDef ty fun args body -> unlines [ppHeader "define" ty fun args, ppBody body]
  where
    ppArgument (ty, arg) = unwords [ppType ty, arg]
    ppBody body = unlines ["{", unlines (map ppInstruction body) , "}"]
    ppHeader decl ty fun args = unwords [
      decl, ppType ty, '@':fun,
      parens (commaSep (map ppArgument args))]


ppValue :: Value -> String
ppValue v = case v of
  Var x -> '%':x
  Global x -> '@':x

ppType :: Type -> String
ppType t = case t of
  VoidType -> "void"
  IntType n -> "i" ++ show n
  DoubleType -> "double"

ppInstruction :: Instruction -> String
ppInstruction i = case i of
  RetVoid -> "ret void"
  Ret t v -> unwords [ppType t, ppValue v]
  Br l -> unwords ["br", l]
  BrCond c l1 l2 -> unwords ["br", "i1", ppValue c, ",", "label", l1, ",", "label", l2]
