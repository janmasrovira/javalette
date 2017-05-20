{-# LANGUAGE ViewPatterns #-}
module Javalette.Builtin.List (
  builtinListsTransform
  ) where

import           Data.Generics.Uniplate.Data
import           Data.Set                       (Set)
import qualified Data.Set                       as Set
import           Extra
import           Javalette.Common
import           Javalette.Grammar.AbsJavalette

-- | This transformation should be applied before the preprocess.
builtinListsTransform :: Program -> Program
builtinListsTransform p0 = transdProg
  where
    tyelems = Set.toList (collectListElemTypes p0)
    (Prog ds1) = desugarLists p0
    p2 = Prog (concatMap jlistTypeInstance tyelems ++ ds1)
    transdProg = substListTypes p2

jlistTypeInstance :: Type -> [TopDef]
jlistTypeInstance tyelem =
  [ templateNodeStructDef tyelem
  , templateListClassDef tyelem
  , templateStaticConsDef tyelem ]
  ++ [templateStaticEnumDef | tyelem == Int]

-- | Apply before substituting types.
desugarLists :: Program -> Program
desugarLists = transformBi subs
  where
    subs :: Expr -> Expr
    subs (EListLit (noTemplate -> tyelem) elems) =
      foldr staticCons (ENew (NoTemplate (List (NoTemplate tyelem)))) elems
      where
        staticCons :: Expr -> Expr -> Expr
        staticCons ele acc = EApp (staticConsIdent tyelem) [acc, ele]
    subs (EEnum ini end) = EApp staticEnumIdent [ini, end]
    subs (EListCompr tyelem expr lss) =
      EBlockDecl (NoTemplate (List (tyelem))) listVarIdent (
      Block (Ass (LhsIdent listVarIdent) (ENew (NoTemplate (List tyelem)))
             : desugarLStmts lss))
        where
          desugarLStmts :: [ListComprStmt] -> [Stmt]
          desugarLStmts (s:ss) = case s of
            LGenerator tyvar var lst -> [
              Decl (NoTemplate (List tyvar)) [Init itVarIdent (EMethodCall lst iteratorIdent [])]
              , While (Not (EMethodCall (EVar itVarIdent) emptyIdent []))
                (BStmt $ Block $ [
                    Decl tyvar [Init var (EMethodCall (EVar itVarIdent) popIdent [])]
                    ] ++ desugarLStmts ss)
              ]
            LDecl ty var val -> [
              BStmt $ Block (
                  Decl ty [Init var val]
                  : desugarLStmts ss
                  )]
            LGuard cond -> [
              Cond cond (BStmt (Block (desugarLStmts ss)))
              ]
          desugarLStmts [] =
            [SExp (EMethodCall (EVar (listVarIdent)) appendIdent [expr])]
          listVarIdent = Ident "internal.listcomp"
          itVarIdent = Ident "internal.it"
    subs e = e

collectListElemTypes :: Program -> Set Type
collectListElemTypes p =
  Set.fromList $ [ noTemplate tyelem | EListLit tyelem _ <- universeBi p ] ++
  -- [ Int | a@(EEnum _ _) <- universeBi p ] ++
  [ error $ "enum: " ++ show a | a@(EEnum _ _) <- universeBi p ] ++
  [ noTemplate tyelem | List tyelem <- universeBi p ]

substListTypes :: Program -> Program
substListTypes = rewriteBi subs
  where
    subs ty
      | List (noTemplate -> tyelem) <- ty = Just (listType tyelem)
      | otherwise = Nothing

listType :: Type -> Type
listType = CustomTy . listIdent

listIdent :: Type -> Ident
listIdent tyelem = typeToIdent (List (NoTemplate tyelem))

emptyIdent :: Ident
emptyIdent = Ident "empty"

iteratorIdent :: Ident
iteratorIdent = Ident "iterator"

popIdent :: Ident
popIdent = Ident "pop"

appendIdent :: Ident
appendIdent = Ident "append"

nodeType :: Type -> Type
nodeType = CustomTy . templateNodeIdent

nodePtrType :: Type -> Type
nodePtrType = Pointer . nodeType

templateNodeIdent :: Type -> Ident
templateNodeIdent tyelem = Ident ("jlist.node." ++ typeToIdentStr tyelem)

staticConsIdent :: Type -> Ident
staticConsIdent tyelem = Ident ("jlist.cons." ++ typeToIdentStr tyelem)

staticEnumIdent :: Ident
staticEnumIdent = Ident ("jlist.enum." ++ typeToIdentStr Int)


templateNodeStructDef :: Type -> TopDef
templateNodeStructDef tyelem =
  NoTemplateDef $ StructDef
    (templateNodeIdent tyelem)
    [ DeclItem (NoTemplate tyelem) [Ident "elem"]
    , DeclItem (NoTemplate $ Pointer (CustomTy (templateNodeIdent tyelem))) [Ident "next"]
    ]

templateStaticConsDef :: Type -> TopDef
templateStaticConsDef tyelem =
  NoTemplateDef $ TopFunDef
    (FunDef
       (listType tyelem)
       (staticConsIdent tyelem)
       [Argument (NoTemplate $ listType tyelem) (Ident "l"), Argument (NoTemplate tyelem) (Ident "x")]
       (Block
          [ SExp
              (EMethodCall (EVar (Ident "l")) (Ident "cons") [EVar (Ident "x")])
          , Return (EVar (Ident "l"))
          ]))

templateStaticEnumDef :: TopDef
templateStaticEnumDef = let tyelem = Int in
  NoTemplateDef $ TopFunDef
    (FunDef
       (listType tyelem)
       staticEnumIdent
       [Argument (NoTemplate Int) (Ident "a"), Argument (NoTemplate Int) (Ident "b")]
       (Block
          [ Decl
              (NoTemplate (CustomTy (listIdent tyelem)))
              [Init (Ident "l") (ENew (NoTemplate (CustomTy (listIdent tyelem))))]
          , While
              (ERel (EVar (Ident "a")) LE (EVar (Ident "b")))
              (BStmt
                 (Block
                    [ SExp
                        (EMethodCall
                           (EVar (Ident "l"))
                           appendIdent
                           [EVar (Ident "a")])
                    , Incr (Ident "a")
                    ]))
          , Return (EVar (Ident "l"))
          ]))

templateListClassDef :: Type -> TopDef
templateListClassDef t = templateStaticEnumDef
-- templateListClassDef tyelem =
--   let identSetPtr = Ident "private.setPtr"
--       identGetPtr = Ident "private.getPtr"
--       identPtrAt = Ident "private.ptrAt"
--   in ClassDef
--        (NoParent (listIdent tyelem))
--        [ ClassField
--            (DeclItem
--               (Pointer (CustomTy (templateNodeIdent tyelem)))
--               [Ident "first"])
--        , ClassMethod
--            (FunDef
--               Void
--               (Ident "concat")
--               [Argument (listType tyelem) (Ident "l")]
--               (Block
--                  [ Cond
--                      (EMethodCall ESelf (Ident "empty") [])
--                      (BStmt
--                         (Block
--                            [ Ass
--                                (LhsIdent (Ident "first"))
--                                (EMethodCall
--                                   (EVar (Ident "l"))
--                                   identGetPtr
--                                   [])
--                            , VReturn
--                            ]))
--                  , Decl
--                      (nodePtrType tyelem)
--                      [ Init
--                          (Ident "last")
--                          (EMethodCall
--                             ESelf
--                             identPtrAt
--                             [ EAdd
--                                 (EMethodCall ESelf (Ident "length") [])
--                                 Minus
--                                 (ELitInt 1)
--                             ])
--                      ]
--                  , Ass
--                      (LhsPtr (Ident "last") (Ident "next"))
--                      (EMethodCall (EVar (Ident "l")) identGetPtr [])
--                  ]))
--        , ClassMethod
--            (FunDef
--               Void
--               (Ident "vpop")
--               []
--               (Block
--                  [ Ass
--                      (LhsIdent (Ident "first"))
--                      (EDeref (EVar (Ident "first")) (Ident "next"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               (listType tyelem)
--               (Ident "shallowCopy")
--               []
--               (Block
--                  [ Decl
--                      (listType tyelem)
--                      [Init (Ident "c") (ENew (listType tyelem))]
--                  , Decl
--                      (Array tyelem)
--                      [Init (Ident "a") (EMethodCall ESelf (Ident "toArray") [])]
--                  , Decl
--                      Int
--                      [ Init
--                          (Ident "i")
--                          (EAdd
--                             (EField (EVar (Ident "a")) (Ident "length"))
--                             Minus
--                             (ELitInt 1))
--                      ]
--                  , While
--                      (ERel (EVar (Ident "i")) GE (ELitInt 0))
--                      (BStmt
--                         (Block
--                            [ SExp
--                                (EMethodCall
--                                   (EVar (Ident "c"))
--                                   (Ident "cons")
--                                   [ EArrIx
--                                       (EVar (Ident "a"))
--                                       [ArrIx (EVar (Ident "i"))]
--                                   ])
--                            , Decr (Ident "i")
--                            ]))
--                  , Return (EVar (Ident "c"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               (Array tyelem)
--               (Ident "toArray")
--               []
--               (Block
--                  [ Decl
--                      (listType tyelem)
--                      [Init (Ident "it") (EMethodCall ESelf iteratorIdent [])]
--                  , Decl
--                      (Array tyelem)
--                      [ Init
--                          (Ident "a")
--                          (EArrInit
--                             tyelem
--                             [ArrIx (EMethodCall ESelf (Ident "length") [])])
--                      ]
--                  , Decl Int [Init (Ident "i") (ELitInt 0)]
--                  , While
--                      (ERel
--                         (EVar (Ident "i"))
--                         LTH
--                         (EField (EVar (Ident "a")) (Ident "length")))
--                      (BStmt
--                         (Block
--                            [ Ass
--                                (LhsArray (Ident "a") [ArrIx (EVar (Ident "i"))])
--                                (EMethodCall (EVar (Ident "it")) popIdent [])
--                            , Incr (Ident "i")
--                            ]))
--                  , Return (EVar (Ident "a"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               tyelem
--               (Ident "remove")
--               [Argument Int (Ident "ix")]
--               (Block
--                  [ Decl tyelem [NoInit (Ident "r")]
--                  , CondElse
--                      (ERel (EVar (Ident "ix")) EQU (ELitInt 0))
--                      (BStmt
--                         (Block
--                            [ Ass
--                                (LhsIdent (Ident "r"))
--                                (EDeref (EVar (Ident "first")) (Ident "elem"))
--                            , Ass
--                                (LhsIdent (Ident "first"))
--                                (EDeref (EVar (Ident "first")) (Ident "next"))
--                            ]))
--                      (BStmt
--                         (Block
--                            [ Decl
--                                (nodePtrType tyelem)
--                                [ Init
--                                    (Ident "prev")
--                                    (EMethodCall
--                                       ESelf
--                                       identPtrAt
--                                       [ EAdd
--                                           (EVar (Ident "ix"))
--                                           Minus
--                                           (ELitInt 1)
--                                       ])
--                                ]
--                            , Ass
--                                (LhsIdent (Ident "r"))
--                                (EDeref
--                                   (EDeref (EVar (Ident "prev")) (Ident "next"))
--                                   (Ident "elem"))
--                            , Ass
--                                (LhsPtr (Ident "prev") (Ident "next"))
--                                (EDeref
--                                   (EDeref (EVar (Ident "prev")) (Ident "next"))
--                                   (Ident "next"))
--                            ]))
--                  , Return (EVar (Ident "r"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               Void
--               (Ident "insert")
--               [Argument Int (Ident "ix"), Argument tyelem (Ident "x")]
--               (Block
--                  [ Decl
--                      (nodePtrType tyelem)
--                      [Init (Ident "xnode") (ENew (nodeType tyelem))]
--                  , Ass
--                      (LhsPtr (Ident "xnode") (Ident "elem"))
--                      (EVar (Ident "x"))
--                  , CondElse
--                      (ERel (EVar (Ident "ix")) EQU (ELitInt 0))
--                      (BStmt
--                         (Block
--                            [ Ass
--                                (LhsPtr (Ident "xnode") (Ident "next"))
--                                (EVar (Ident "first"))
--                            , Ass
--                                (LhsIdent (Ident "first"))
--                                (EVar (Ident "xnode"))
--                            ]))
--                      (BStmt
--                         (Block
--                            [ Decl
--                                (nodePtrType tyelem)
--                                [ Init
--                                    (Ident "p")
--                                    (EMethodCall
--                                       ESelf
--                                       identPtrAt
--                                       [ EAdd
--                                           (EVar (Ident "ix"))
--                                           Minus
--                                           (ELitInt 1)
--                                       ])
--                                ]
--                            , Ass
--                                (LhsPtr (Ident "xnode") (Ident "next"))
--                                (EDeref (EVar (Ident "p")) (Ident "next"))
--                            , Ass
--                                (LhsPtr (Ident "p") (Ident "next"))
--                                (EVar (Ident "xnode"))
--                            ]))
--                  ]))
--        , ClassMethod
--            (FunDef
--               Void
--               appendIdent
--               [Argument tyelem (Ident "d")]
--               (Block
--                  [ SExp
--                      (EMethodCall
--                         ESelf
--                         (Ident "insert")
--                         [ EMethodCall ESelf (Ident "length") []
--                         , EVar (Ident "d")
--                         ])
--                  ]))
--        , ClassMethod
--            (FunDef
--               Void
--               (Ident "cons")
--               [Argument tyelem (Ident "x")]
--               (Block
--                  [ SExp
--                      (EMethodCall
--                         ESelf
--                         (Ident "insert")
--                         [ELitInt 0, EVar (Ident "x")])
--                  ]))
--        , ClassMethod
--            (FunDef
--               tyelem
--               popIdent
--               []
--               (Block [Return (EMethodCall ESelf (Ident "remove") [ELitInt 0])]))
--        , ClassMethod
--            (FunDef
--               (CustomTy (listIdent tyelem))
--               iteratorIdent
--               []
--               (Block
--                  [ Decl
--                      (CustomTy (listIdent tyelem))
--                      [Init (Ident "l") (ENew (CustomTy (listIdent tyelem)))]
--                  , SExp
--                      (EMethodCall
--                         (EVar (Ident "l"))
--                         identSetPtr
--                         [EMethodCall ESelf identGetPtr []])
--                  , Return (EVar (Ident "l"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               (nodePtrType tyelem)
--               identPtrAt
--               [Argument Int (Ident "ix")]
--               (Block
--                  [ Decl
--                      (nodePtrType tyelem)
--                      [Init (Ident "r") (EVar (Ident "first"))]
--                  , While
--                      (ERel (EVar (Ident "ix")) GTH (ELitInt 0))
--                      (BStmt
--                         (Block
--                            [ Decr (Ident "ix")
--                            , Ass
--                                (LhsIdent (Ident "r"))
--                                (EDeref (EVar (Ident "r")) (Ident "next"))
--                            ]))
--                  , Return (EVar (Ident "r"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               Void
--               (Ident "set")
--               [Argument Int (Ident "ix"), Argument tyelem (Ident "x")]
--               (Block
--                  [ Decl
--                      (nodePtrType tyelem)
--                      [ Init
--                          (Ident "p")
--                          (EMethodCall ESelf identPtrAt [EVar (Ident "ix")])
--                      ]
--                  , Ass (LhsPtr (Ident "p") (Ident "elem")) (EVar (Ident "x"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               tyelem
--               (Ident "at")
--               [Argument Int (Ident "ix")]
--               (Block
--                  [ Decl
--                      (nodePtrType tyelem)
--                      [ Init
--                          (Ident "p")
--                          (EMethodCall ESelf identPtrAt [EVar (Ident "ix")])
--                      ]
--                  , Return (EDeref (EVar (Ident "p")) (Ident "elem"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               (nodePtrType tyelem)
--               identGetPtr
--               []
--               (Block [Return (EVar (Ident "first"))]))
--        , ClassMethod
--            (FunDef
--               Void
--               identSetPtr
--               [Argument (nodePtrType tyelem) (Ident "ptr")]
--               (Block [Ass (LhsIdent (Ident "first")) (EVar (Ident "ptr"))]))
--        , ClassMethod
--            (FunDef
--               Bool
--               emptyIdent
--               []
--               (Block
--                  [ Return
--                      (ERel
--                         (ELitInt 0)
--                         EQU
--                         (EMethodCall ESelf (Ident "length") []))
--                  ]))
--        , ClassMethod
--            (FunDef
--               Int
--               (Ident "length")
--               []
--               (Block
--                  [ Decl
--                      (Pointer (CustomTy (templateNodeIdent tyelem)))
--                      [Init (Ident "tmp") (EVar (Ident "first"))]
--                  , Decl Int [Init (Ident "l") (ELitInt 0)]
--                  , While
--                      (ERel
--                         (EVar (Ident "tmp"))
--                         NE
--                         (ENullPtr
--                            (Pointer (CustomTy (templateNodeIdent tyelem)))))
--                      (BStmt
--                         (Block
--                            [ Incr (Ident "l")
--                            , Ass
--                                (LhsIdent (Ident "tmp"))
--                                (EDeref (EVar (Ident "tmp")) (Ident "next"))
--                            ]))
--                  , Return (EVar (Ident "l"))
--                  ]))
--        , ClassMethod
--            (FunDef
--               tyelem
--               (Ident "head")
--               []
--               (Block [Return (EDeref (EVar (Ident "first")) (Ident "elem"))]))
--        ]
