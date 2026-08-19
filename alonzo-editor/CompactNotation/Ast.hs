{-# LANGUAGE DeriveDataTypeable #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use record patterns" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Replace case with maybe" #-}

module CompactNotation.Ast where

import Prelude
  ( Bool (..),
    Either (..),
    Eq (..),
    Int (..),
    Maybe (..),
    Read,
    Show,
    String,
    all,
    any,
    break,
    concat,
    concatMap,
    error,
    elem,
    filter,
    fst,
    foldr1,
    length,
    lookup,
    map,
    notElem,
    null,
    reverse,
    snd,
    ($),
    (&&),
    (||),
    (++),
    (.),
    (>),
    (>=),
    (-),
    otherwise,
  )

import Data.Data (Data, cast, gmapM, gmapQ)
import Data.List (intercalate)

type BaseTypeSymbol = String

type VarSymbol = String

type ConSymbol = String

data Type
  = TyAliasRef String
  -- Internal graph-backed type used by the checker. It is never accepted from
  -- or emitted to the compact-notation API.
  | ResolvedTy Int Type
  -- Table 4.2 (Simple Type Theory)
  | BoolTy
  | BaseTy BaseTypeSymbol
  | FunTy Type Type
  | ProdTy Type Type
  -- Table 6.5 (Simple Type Theory)
  | SetTy Type
  -- Table 6.6 (Simple Type Theory)
  | TupleTy [Type]
  deriving (Show, Read, Data)

data TypeKey
  = KeyBoolTy
  | KeyBaseTy BaseTypeSymbol
  | KeyFunTy TypeKey TypeKey
  | KeyProdTy TypeKey TypeKey
  | KeyEmptyTupleTy
  | KeyTyAliasRef String
  deriving (Eq)

instance Eq Type where
  ResolvedTy leftId _ == ResolvedTy rightId _ = leftId == rightId
  ResolvedTy _ body == other = body == other
  other == ResolvedTy _ body = other == body
  a == b = typeKey a == typeKey b

typeKey :: Type -> TypeKey
typeKey BoolTy = KeyBoolTy
typeKey (BaseTy name) = KeyBaseTy name
typeKey (FunTy alpha beta) = KeyFunTy (typeKey alpha) (typeKey beta)
typeKey (ProdTy alpha beta) = KeyProdTy (typeKey alpha) (typeKey beta)
typeKey (SetTy alpha) = KeyFunTy (typeKey alpha) KeyBoolTy
typeKey (TupleTy []) = KeyEmptyTupleTy
typeKey (TupleTy [alpha]) = typeKey alpha
typeKey (TupleTy (alpha : rest)) = KeyProdTy (typeKey alpha) (typeKey (TupleTy rest))
typeKey (TyAliasRef name) = KeyTyAliasRef name
typeKey (ResolvedTy _ body) = typeKey body

setTy :: Type -> Type
setTy = SetTy

tupleTypeErrorMessage :: String
tupleTypeErrorMessage = "TupleTy requires at least one component type."

normalizeTupleTypes :: Type -> Either String Type
normalizeTupleTypes BoolTy =
  Right BoolTy
normalizeTupleTypes (BaseTy name) =
  Right (BaseTy name)
normalizeTupleTypes (FunTy alpha beta) =
  case normalizeTupleTypes alpha of
    Left err -> Left err
    Right alpha' ->
      case normalizeTupleTypes beta of
        Left err -> Left err
        Right beta' -> Right (FunTy alpha' beta')
normalizeTupleTypes (ProdTy alpha beta) =
  case normalizeTupleTypes alpha of
    Left err -> Left err
    Right alpha' ->
      case normalizeTupleTypes beta of
        Left err -> Left err
        Right beta' -> Right (ProdTy alpha' beta')
normalizeTupleTypes (SetTy alpha) =
  case normalizeTupleTypes alpha of
    Left err -> Left err
    Right alpha' -> Right (SetTy alpha')
normalizeTupleTypes (TupleTy []) =
  Left tupleTypeErrorMessage
normalizeTupleTypes (TupleTy [alpha]) =
  normalizeTupleTypes alpha
normalizeTupleTypes (TupleTy (alpha : rest)) =
  normalizeTupleTypes (ProdTy alpha (TupleTy rest))
normalizeTupleTypes (TyAliasRef name) =
  Right (TyAliasRef name)
normalizeTupleTypes (ResolvedTy typeId body) =
  Right (ResolvedTy typeId body)

validateType :: Type -> Either String ()
validateType ty
  | containsResolvedType ty = Left "ResolvedTy is an internal canonical type and cannot appear in compact input."
  | otherwise =
      case normalizeTupleTypes ty of
        Left err -> Left err
        Right _ -> Right ()

containsResolvedType :: Type -> Bool
containsResolvedType ty =
  case ty of
    ResolvedTy _ _ -> True
    FunTy domain codomain -> containsResolvedType domain || containsResolvedType codomain
    ProdTy left right -> containsResolvedType left || containsResolvedType right
    SetTy element -> containsResolvedType element
    TupleTy components -> any containsResolvedType components
    _ -> False

-- Renders a type in compact notation (per the book: omicron, alpha -> beta,
-- alpha x beta, {alpha}) for use in plain-text error messages.
prettyType :: Type -> String
prettyType ty =
  case ty of
    BoolTy -> "\959"
    BaseTy name -> prettyTypeName name
    FunTy alpha beta -> "(" ++ prettyType alpha ++ " \8594 " ++ prettyType beta ++ ")"
    ProdTy alpha beta -> "(" ++ prettyType alpha ++ " \215 " ++ prettyType beta ++ ")"
    SetTy alpha -> "{" ++ prettyType alpha ++ "}"
    TupleTy tys -> "(" ++ intercalate " \215 " (map prettyType tys) ++ ")"
    TyAliasRef name -> name
    ResolvedTy _ body -> prettyType body

prettyTypeName :: String -> String
prettyTypeName "\\_" = "_"
prettyTypeName ('\\' : name) =
  case lookup base greekLetters of
    Just glyph -> glyph ++ suffix
    Nothing -> '\\' : name
  where
    (base, suffix) = break (== '_') name
prettyTypeName name = name

greekLetters :: [(String, String)]
greekLetters =
  [ ("alpha", "\945"),
    ("beta", "\946"),
    ("gamma", "\947"),
    ("delta", "\948"),
    ("epsilon", "\949"),
    ("zeta", "\950"),
    ("eta", "\951"),
    ("theta", "\952"),
    ("iota", "\953"),
    ("kappa", "\954"),
    ("lambda", "\955"),
    ("mu", "\956"),
    ("nu", "\957"),
    ("xi", "\958"),
    ("omicron", "\959"),
    ("pi", "\960"),
    ("rho", "\961"),
    ("sigma", "\963"),
    ("tau", "\964"),
    ("upsilon", "\965"),
    ("phi", "\966"),
    ("chi", "\967"),
    ("psi", "\968"),
    ("omega", "\969")
  ]

functionType :: Type -> Maybe (Type, Type)
functionType ty =
  case unwrapResolvedType ty of
    FunTy alpha beta -> Just (alpha, beta)
    SetTy alpha -> Just (alpha, BoolTy)
    _ -> Nothing

unwrapResolvedType :: Type -> Type
unwrapResolvedType (ResolvedTy _ body) = body
unwrapResolvedType ty =
  case normalizeTupleTypes ty of
    Right normalized -> normalized
    Left _ -> ty

{-
functionType ty =
  case normalizeTupleTypes ty of
    Right (FunTy alpha beta) -> Just (alpha, beta)
    Right (SetTy alpha) -> Just (alpha, BoolTy)
    _ -> Nothing
-}

productType :: Type -> Maybe (Type, Type)
productType ty =
  case unwrapResolvedType ty of
    ProdTy alpha beta -> Just (alpha, beta)
    _ -> Nothing

binaryFunctionType :: Type -> Maybe (Type, Type, Type)
binaryFunctionType ty =
  case functionType ty of
    Just (alpha, resultTy) ->
      case functionType resultTy of
        Just (beta, gamma) -> Just (alpha, beta, gamma)
        Nothing -> Nothing
    Nothing -> Nothing

binOpResultType :: Type -> Type -> Maybe Type
binOpResultType operandTy opTy =
  case functionType opTy of
    Just (argumentTy, z) ->
      case productType argumentTy of
        Just (x, y) ->
          if operandTy == x && x == y then Just z else curriedResult
        Nothing -> curriedResult
    Nothing -> curriedResult
  where
    curriedResult =
      case binaryFunctionType opTy of
        Just (x, y, z) ->
          if operandTy == x && x == y then Just z else Nothing
        Nothing -> Nothing

setElementTypeResult :: Type -> Maybe Type
setElementTypeResult ty =
  case unwrapResolvedType ty of
    SetTy alpha -> Just alpha
    FunTy alpha result | result == BoolTy -> Just alpha
    _ -> Nothing

data Expr
  = AliasRef String
  -- Table 4.3 (Simple Type Theory)
  | Var VarSymbol Type
  | Con ConSymbol Type
  | Eq Expr Expr
  | FunApp Expr Expr
  | FunAbs Expr Expr
  | DefDes Expr Expr
  | OrdPair Expr Expr
  -- Table 6.1 (Simple Type Theory)
  | TruePC
  | FalsePC
  | AndPC
  | And Expr Expr
  | ImplPC
  | Impl Expr Expr
  | NegPC
  | Neg Expr
  | OrPC
  | Or Expr Expr
  -- Table 6.2 (Simple Type Theory)
  | Bin Expr Expr Expr
  | Iff Expr Expr
  | NEq Expr Expr
  | LE Expr Expr
  | GE Expr Expr
  | LT Expr Expr
  | GT Expr Expr
  | Eq2 Expr Expr Expr
  | Bin2 Expr Expr Expr Expr Expr
  -- Table 6.3 (Simple Type Theory)
  | Forall Expr Expr
  | Forsome Expr Expr
  | ForsomeU Expr Expr
  -- Table 6.4 (Simple Type Theory)
  | BotPC Type
  | EmpFunPC Type Type
  | IsDef Expr
  | IsUndef Expr
  | QEq Expr Expr
  | NQEq Expr Expr
  | If Expr Expr Expr
  -- Table 6.5 (Simple Type Theory)
  | In Expr Expr
  | NIn Expr Expr
  | Set Expr Expr
  | EmpSetPC Type
  | EmpSetAltPC Type
  | UnivSetPC Type
  | FinSetPC Int Type
  | FinSet [Expr]
  | SubseteqPC Type
  | SubsetLE Expr Expr
  | SubsetGE Expr Expr
  | SubsetLT Expr Expr
  | SubsetGT Expr Expr
  | UnionPC Type
  | IntersPC Type
  | ComplPC Type
  | Compl Expr
  | SetDiffPC Type
  -- Table 6.6 (Simple Type Theory)
  | Tuple [Expr]
  | FstPC Type Type
  | SndPC Type Type
  -- Table 6.7 (Simple Type Theory)
  | IdFunPC Type
  | DomPC Type Type
  | RanPC Type Type
  | SubfuneqPC Type Type
  | SubfunLE Expr Expr
  | SubfunGE Expr Expr
  | SubfunLT Expr Expr
  | SubfunGT Expr Expr
  | FunCompPC Type Type Type
  | FunComp Expr Expr
  | RestrictPC Type Type
  | Restrict Expr Expr
  -- Table 6.8 (Simple Type Theory)
  | TOTAL Expr
  | TOTAL2 Expr
  | SURJ Expr
  | SURJ2 Expr
  | INJ Expr
  | INJ2 Expr
  | BIJ Expr
  | DISTINCT [Expr]
  -- Table 6.9 (Simple Type Theory)
  | FunAbsQTy Expr Expr Expr
  | ForallQTy Expr Expr Expr
  | ForsomeQTy Expr Expr Expr
  | DefDesQTy Expr Expr Expr
  | IsDefInQTy Expr Expr
  | IsUndefInQTy Expr Expr
  | FunQTyPC Type Type
  | FunQTyQQ Expr Expr
  | FunQTyTQ Type Expr
  | FunQTyQT Expr Type
  | ProdQTyPC Type Type
  | ProdQTyQQ Expr Expr
  | ProdQTyTQ Type Expr
  | ProdQTyQT Expr Type
  | SetQTy Expr
  | TOTAL_ON Expr Expr Expr
  | TOTAL_ON2 Expr Expr Expr Expr
  | SURJ_ON Expr Expr Expr
  | SURJ_ON2 Expr Expr Expr Expr
  | INJ_ON Expr Expr
  | INJ_ON2 Expr Expr Expr
  | BIJ_ON Expr Expr Expr
  | INF Expr
  | FIN Expr
  | COUNT Expr
  -- Table 6.10 (Simple Type Theory)
  | PiPC Type Type
  | Pi Expr Expr Expr
  | SigmaPC Type Type
  | Sigma Expr Expr Expr
  -- Table 11.1 (Simple Type Theory)
  | SequencesPC Type
  | SeqQTy Type
  | StreamsPC Type
  | SeqInfQTy Type
  | ListsPC Type
  | SeqFinQTy Type
  | ConsPC Type
  | Cons Expr Expr
  | HeadPC Type
  | TailPC Type
  | NilPC Type
  | List [Expr]
  | LenPC Type
  | Len Expr
  | AppendPC Type
  | NlistsPC Type
  | SeqNFinQTy Type Expr
  -- Table 13.1 (Simple Type Theory)
  | Minus Expr
  | Recip Expr
  | Frac Expr Expr
  | Abs Expr
  | Sqrt Expr
  | Norm Expr
  | Sum Expr Expr Expr Expr
  | Prod Expr Expr Expr Expr
  | Lim Expr Expr Expr
  | RightLim Expr Expr Expr
  | LeftLim Expr Expr Expr
  | LimSeq Expr Expr
  | Integral Expr Expr Expr Expr
  -- Table 9 (Monoid Theory in Alonzo)
  | SetOpPC Type Type Type
  | FunCompPairPC Type Type Type
  | FunCompPair Expr Expr
  | FunAppPairPC Type Type
  -- Table 10 (Monoid Theory in Alonzo)
  | MONOID Expr Expr Expr
  | COM_MONOID Expr Expr Expr
  | MON_ACTION Expr Expr Expr Expr Expr
  | MON_HOMOM Expr Expr Expr Expr Expr Expr Expr
  -- Table 13 (Monoid Theory in Alonzo)
  | CatApp Expr Expr
  | SetCatApp Expr Expr
  | IterCat Expr Expr Expr Expr
  deriving (Show, Read, Eq, Data)
