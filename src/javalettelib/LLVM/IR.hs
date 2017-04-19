module LLVM.IR where

import Extra

data Type =
  IntegerType Int
  | VoidType
  | DoubleType
  | Pointer Type
  deriving (Show)

data Var =
  NVar String
  | UVar Int
  | Global String
  deriving (Show)

data Value =
  Var Var
  | IntLit Int
  | DoubleLit Double
  deriving (Show)

type Label = String
type Argument = (Type, String)

data BasicBlock =
  BasicBlock Label [Assigned Instruction] Terminator
  deriving (Show)

data TopDef =
  DefineDef Type String [Argument] [BasicBlock]
  | DeclareDef Type String [Argument]
  deriving (Show)

newtype Module = Module [TopDef]
  deriving (Show)

data Assigned a =
  Var := a
  | NoAssigned a
  deriving (Show)

data Instruction =
  Call Type String [Argument]
  | Alloca1 Type
  | Store Type Var Value
  | Load Type Var
  | Add Type Value Value
  | Sub Type Value Value
  | Mul Type Value Value
  | SDiv Type Value Value
  | SRem Type Value Value
  | FAdd Type Value Value
  | FSub Type Value Value
  | FMul Type Value Value
  | FDiv Type Value Value
  | ICmp IComparison Type Value Value
  | FCmp FComparison Type Value Value
  deriving (Show)

data Terminator =
  RetVoid
  | Ret Type Value
  | BrCond Value Label Label
  | Br Label
  deriving (Show)

data IComparison =
  Eq
  | NotEq
  | SGT
  | SLT
  | SLE
  | SGE
  deriving (Show)

data FComparison =
  OEq
  | ONE
  | OGT
  | OGE
  | OLT
  | OLE
  deriving (Show)

ppModule :: Module -> String
ppModule (Module ds) = unlines (map ppTopDef ds)

ppTopDef :: TopDef -> String
ppTopDef td = case td of
  DeclareDef ty fun args -> ppHeader "declare" ty fun args
  DefineDef ty fun args blocks -> unlines [ppHeader "define" ty fun args, ppBlocks blocks]
  where
    ppBlocks = unlines . map ppBlock
    ppBlock (BasicBlock l body term) = unlines [ppLabel l, ppBody body, ppTerm term]
    ppTerm t = case t of
      Br l -> unwords ["br", l]
      BrCond c l1 l2 -> unwords
        ["br", "i1", ppValue c, ",", ppLabelRef l1, ",", ppLabelRef l2]
      RetVoid -> "ret void"
      Ret t v -> unwords [ppType t, ppValue v]
    ppLabel l = l ++ ":"
    ppLabelRef l = unwords ["label", '%':l]
    ppBody body = unlines ["{", unlines (map (ppAssigned ppInstruction) body) , "}"]
    ppHeader decl ty fun args = unwords [decl, ppType ty, '@':fun, ppArgumentsParens args]

ppArgument :: (Type, String) -> String
ppArgument (ty, arg) = unwords [ppType ty, arg]

ppArguments :: [(Type, String)] -> String
ppArguments args = commaSep (map ppArgument args)

ppArgumentsParens :: [(Type, String)] -> String
ppArgumentsParens = parens . ppArguments

ppVar :: Var -> String
ppVar v = case v of
  NVar x   -> '%':x
  UVar ix  -> '%':show ix
  Global x -> '@':x

ppValue :: Value -> String
ppValue v = case v of
  Var var     -> ppVar var
  IntLit i    -> show i
  DoubleLit d -> show d

ppType :: Type -> String
ppType t = case t of
  VoidType      -> "void"
  IntegerType n -> "i" ++ show n
  DoubleType    -> "double"
  Pointer t'     -> ppType t' ++ "*"

ppAssigned :: (a -> String) -> Assigned a -> String
ppAssigned pp a = case a of
  var := x     -> unwords [ppVar var, "=", pp x]
  NoAssigned x -> pp x

ppInstruction :: Instruction -> String
ppInstruction i = case i of
  Alloca1 ty -> unwords ["alloca", ppType ty]
  Store t ptr val -> unwords
    ["store", ppType t, ppValue val, ",", ppType (Pointer t), ppVar ptr]
  Load t ptr -> unwords ["load", ppType t, ",", ppType (Pointer t), ppVar ptr]
  Add t a b -> binop "add" t a b
  Sub t a b -> binop "sub" t a b
  Mul t a b -> binop "mul" t a b
  SDiv t a b -> binop "sdiv" t a b
  SRem t a b -> binop "srem" t a b
  FAdd t a b -> binop "fadd" t a b
  FSub t a b -> binop "fsub" t a b
  FMul t a b -> binop "fmul" t a b
  FDiv t a b -> binop "fdiv" t a b
  ICmp c t a b -> unwords ["icmp", ppIComparison c, ppType t, ppValue a, ",", ppValue b]
  FCmp c t a b -> unwords ["fcmp", ppFComparison c, ppType t, ppValue a, ",", ppValue b]
  Call t fun args -> unwords ["call", ppType t, ppVar (Global fun), ppArgumentsParens args]
  where
    binop op t a b = unwords [op, ppType t, ppValue a, ",", ppValue b]

ppIComparison :: IComparison -> String
ppIComparison c = case c of
  Eq    -> "eq"
  NotEq -> "ne"
  SGT   -> "sgt"
  SLT   -> "slt"
  SLE   -> "sle"
  SGE   -> "sge"

ppFComparison :: FComparison -> String
ppFComparison c = case c of
  OEq -> "oeq"
  ONE -> "one"
  OGT -> "ogt"
  OGE -> "oge"
  OLT -> "olt"
  OLE -> "ole"
