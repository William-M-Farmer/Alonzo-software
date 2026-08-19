{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module CompactJson where

import CompactNotation (Expr)
import qualified CompactNotation as C
import Data.Aeson
import GHC.Generics

typeToJson :: C.Type -> Value
typeToJson ty =
  case ty of
    C.BoolTy ->
      object ["kind" .= ("BoolTy" :: String)]
    C.BaseTy ident ->
      object
        [ "kind" .= ("BaseTy" :: String),
          "ident" .= ident
        ]
    C.FunTy parameter returnTy ->
      object
        [ "kind" .= ("FunTy" :: String),
          "domain" .= typeToJson parameter,
          "codomain" .= typeToJson returnTy
        ]
    C.ProdTy firstTy secondTy ->
      object
        [ "kind" .= ("ProdTy" :: String),
          "a" .= typeToJson firstTy,
          "b" .= typeToJson secondTy
        ]
    C.SetTy elementTy ->
      object
        [ "kind" .= ("SetTy" :: String),
          "element" .= typeToJson elementTy
        ]
    C.TupleTy [] ->
      error C.tupleTypeErrorMessage
    C.TupleTy elementTypes ->
      object
        [ "kind" .= ("TupleTy" :: String),
          "elements" .= map typeToJson elementTypes
        ]
    C.TyAliasRef name ->
      object
        [ "kind" .= ("TyAliasRef" :: String),
          "name" .= name
        ]

compactToJson :: Expr -> Value
compactToJson compact =
  case compact of
    C.AliasRef name ->
      object
        [ "kind" .= ("AliasRef" :: String),
          "name" .= name
        ]
    C.Var ident ty ->
      object
        [ "kind" .= ("Var" :: String),
          "ident" .= ident,
          "type" .= typeToJson ty
        ]
    C.Con ident ty ->
      object
        [ "kind" .= ("Con" :: String),
          "ident" .= ident,
          "type" .= typeToJson ty
        ]
    C.Eq left right ->
      binary "Eq" "left" left "right" right
    C.FunApp func argument ->
      binary "FunApp" "func" func "argument" argument
    C.FunAbs argument body ->
      binary "FunAbs" "argument" argument "body" body
    C.DefDes variable body ->
      binary "DefDes" "variable" variable "body" body
    C.OrdPair a b ->
      binary "OrdPair" "a" a "b" b
    C.TruePC ->
      tag "TruePC"
    C.FalsePC ->
      tag "FalsePC"
    C.AndPC ->
      tag "AndPC"
    C.And a b ->
      binary "And" "a" a "b" b
    C.ImplPC ->
      tag "ImplPC"
    C.Impl a b ->
      binary "Impl" "a" a "b" b
    C.NegPC ->
      tag "NegPC"
    C.Neg expr ->
      unaryExpr "Neg" "expr" expr
    C.OrPC ->
      tag "OrPC"
    C.Or a b ->
      binary "Or" "a" a "b" b
    C.Bin left operator right ->
      object
        [ "kind" .= ("Bin" :: String),
          "left" .= compactToJson left,
          "operator" .= compactToJson operator,
          "right" .= compactToJson right
        ]
    C.Iff left right ->
      binary "Iff" "left" left "right" right
    C.NEq left right ->
      binary "NEq" "left" left "right" right
    C.LE left right ->
      binary "LE" "left" left "right" right
    C.GE left right ->
      binary "GE" "left" left "right" right
    C.LT left right ->
      binary "LT" "left" left "right" right
    C.GT left right ->
      binary "GT" "left" left "right" right
    C.Eq2 a b c ->
      ternary "Eq2" "a" a "b" b "c" c
    C.Bin2 a op1 b op2 c ->
      object
        [ "kind" .= ("Bin2" :: String),
          "a" .= compactToJson a,
          "op1" .= compactToJson op1,
          "b" .= compactToJson b,
          "op2" .= compactToJson op2,
          "c" .= compactToJson c
        ]
    C.Forall variable body ->
      binary "Forall" "variable" variable "body" body
    C.Forsome variable body ->
      binary "Forsome" "variable" variable "body" body
    C.ForsomeU variable body ->
      binary "ForsomeU" "variable" variable "body" body
    C.BotPC ty ->
      unaryType "BotPC" "type" ty
    C.EmpFunPC domain codomain ->
      object
        [ "kind" .= ("EmpFunPC" :: String),
          "domain" .= typeToJson domain,
          "codomain" .= typeToJson codomain
        ]
    C.IsDef expr ->
      unaryExpr "IsDef" "expr" expr
    C.IsUndef expr ->
      unaryExpr "IsUndef" "expr" expr
    C.QEq left right ->
      binary "QEq" "left" left "right" right
    C.NQEq left right ->
      binary "NQEq" "left" left "right" right
    C.If condition thenExpr elseExpr ->
      object
        [ "kind" .= ("If" :: String),
          "condition" .= compactToJson condition,
          "thenExpr" .= compactToJson thenExpr,
          "elseExpr" .= compactToJson elseExpr
        ]
    C.In element set ->
      binary "In" "element" element "set" set
    C.NIn element set ->
      binary "NIn" "element" element "set" set
    C.Set variable body ->
      binary "Set" "variable" variable "body" body
    C.EmpSetPC ty ->
      unaryType "EmpSetPC" "type" ty
    C.EmpSetAltPC ty ->
      unaryType "EmpSetAltPC" "type" ty
    C.UnivSetPC ty ->
      unaryType "UnivSetPC" "type" ty
    C.FinSetPC size ty ->
      object
        [ "kind" .= ("FinSetPC" :: String),
          "size" .= size,
          "type" .= typeToJson ty
        ]
    C.FinSet elements ->
      object
        [ "kind" .= ("FinSet" :: String),
          "elements" .= fmap compactToJson elements
        ]
    C.SubseteqPC ty ->
      unaryType "SubseteqPC" "type" ty
    C.SubsetLE left right ->
      binary "SubsetLE" "left" left "right" right
    C.SubsetGE left right ->
      binary "SubsetGE" "left" left "right" right
    C.SubsetLT left right ->
      binary "SubsetLT" "left" left "right" right
    C.SubsetGT left right ->
      binary "SubsetGT" "left" left "right" right
    C.UnionPC ty ->
      unaryType "UnionPC" "type" ty
    C.IntersPC ty ->
      unaryType "IntersPC" "type" ty
    C.ComplPC ty ->
      unaryType "ComplPC" "type" ty
    C.Compl expr ->
      unaryExpr "Compl" "expr" expr
    C.SetDiffPC ty ->
      unaryType "SetDiffPC" "type" ty
    C.Tuple elements ->
      object
        [ "kind" .= ("Tuple" :: String),
          "elements" .= fmap compactToJson elements
        ]
    C.FstPC a b ->
      binaryType "FstPC" "a" a "b" b
    C.SndPC a b ->
      binaryType "SndPC" "a" a "b" b
    C.IdFunPC ty ->
      unaryType "IdFunPC" "type" ty
    C.DomPC a b ->
      binaryType "DomPC" "a" a "b" b
    C.RanPC a b ->
      binaryType "RanPC" "a" a "b" b
    C.SubfuneqPC a b ->
      binaryType "SubfuneqPC" "a" a "b" b
    C.SubfunLE left right ->
      binary "SubfunLE" "left" left "right" right
    C.SubfunGE left right ->
      binary "SubfunGE" "left" left "right" right
    C.SubfunLT left right ->
      binary "SubfunLT" "left" left "right" right
    C.SubfunGT left right ->
      binary "SubfunGT" "left" left "right" right
    C.FunCompPC a b c ->
      ternaryType "FunCompPC" "a" a "b" b "c" c
    C.FunComp f g ->
      binary "FunComp" "f" f "g" g
    C.RestrictPC a b ->
      binaryType "RestrictPC" "a" a "b" b
    C.Restrict func set ->
      binary "Restrict" "func" func "set" set
    C.TOTAL expr ->
      unaryExpr "TOTAL" "expr" expr
    C.TOTAL2 expr ->
      unaryExpr "TOTAL2" "expr" expr
    C.SURJ expr ->
      unaryExpr "SURJ" "expr" expr
    C.SURJ2 expr ->
      unaryExpr "SURJ2" "expr" expr
    C.INJ expr ->
      unaryExpr "INJ" "expr" expr
    C.INJ2 expr ->
      unaryExpr "INJ2" "expr" expr
    C.BIJ expr ->
      unaryExpr "BIJ" "expr" expr
    C.DISTINCT exprs ->
      object
        [ "kind" .= ("DISTINCT" :: String),
          "exprs" .= fmap compactToJson exprs
        ]
    -- Table 6.9 (Simple Type Theory)
    C.FunAbsQTy variable quasitype body ->
      ternary "FunAbsQTy" "variable" variable "quasitype" quasitype "body" body
    C.ForallQTy variable quasitype body ->
      ternary "ForallQTy" "variable" variable "quasitype" quasitype "body" body
    C.ForsomeQTy variable quasitype body ->
      ternary "ForsomeQTy" "variable" variable "quasitype" quasitype "body" body
    C.DefDesQTy variable quasitype body ->
      ternary "DefDesQTy" "variable" variable "quasitype" quasitype "body" body
    C.IsDefInQTy expr quasitype ->
      binary "IsDefInQTy" "expr" expr "quasitype" quasitype
    C.IsUndefInQTy expr quasitype ->
      binary "IsUndefInQTy" "expr" expr "quasitype" quasitype
    C.FunQTyPC a b ->
      binaryType "FunQTyPC" "a" a "b" b
    C.ProdQTyPC a b ->
      binaryType "ProdQTyPC" "a" a "b" b
    C.SetQTy quasitype ->
      unaryExpr "SetQTy" "quasitype" quasitype
    C.FunQTyQQ domain codomain ->
      binary "FunQTyQQ" "domain" domain "codomain" codomain
    C.FunQTyTQ domain codomain ->
      object
        [ "kind" .= ("FunQTyTQ" :: String),
          "domain" .= typeToJson domain,
          "codomain" .= compactToJson codomain
        ]
    C.FunQTyQT domain codomain ->
      object
        [ "kind" .= ("FunQTyQT" :: String),
          "domain" .= compactToJson domain,
          "codomain" .= typeToJson codomain
        ]
    C.ProdQTyQQ a b ->
      binary "ProdQTyQQ" "a" a "b" b
    C.ProdQTyTQ a b ->
      object
        [ "kind" .= ("ProdQTyTQ" :: String),
          "a" .= typeToJson a,
          "b" .= compactToJson b
        ]
    C.ProdQTyQT a b ->
      object
        [ "kind" .= ("ProdQTyQT" :: String),
          "a" .= compactToJson a,
          "b" .= typeToJson b
        ]
    C.TOTAL_ON func domain codomain ->
      ternary "TOTAL_ON" "func" func "domain" domain "codomain" codomain
    C.TOTAL_ON2 func domain1 domain2 codomain ->
      object
        [ "kind" .= ("TOTAL_ON2" :: String),
          "func" .= compactToJson func,
          "domain1" .= compactToJson domain1,
          "domain2" .= compactToJson domain2,
          "codomain" .= compactToJson codomain
        ]
    C.SURJ_ON func domain codomain ->
      ternary "SURJ_ON" "func" func "domain" domain "codomain" codomain
    C.SURJ_ON2 func domain1 domain2 codomain ->
      object
        [ "kind" .= ("SURJ_ON2" :: String),
          "func" .= compactToJson func,
          "domain1" .= compactToJson domain1,
          "domain2" .= compactToJson domain2,
          "codomain" .= compactToJson codomain
        ]
    C.INJ_ON func domain ->
      binary "INJ_ON" "func" func "domain" domain
    C.INJ_ON2 func domain1 domain2 ->
      ternary "INJ_ON2" "func" func "domain1" domain1 "domain2" domain2
    C.BIJ_ON func domain codomain ->
      ternary "BIJ_ON" "func" func "domain" domain "codomain" codomain
    C.INF quasitype ->
      unaryExpr "INF" "quasitype" quasitype
    C.FIN quasitype ->
      unaryExpr "FIN" "quasitype" quasitype
    C.COUNT quasitype ->
      unaryExpr "COUNT" "quasitype" quasitype
    -- Table 6.10 (Simple Type Theory)
    C.PiPC a b ->
      binaryType "PiPC" "a" a "b" b
    C.Pi variable domain codomain ->
      ternary "Pi" "variable" variable "domain" domain "codomain" codomain
    C.SigmaPC a b ->
      binaryType "SigmaPC" "a" a "b" b
    C.Sigma variable domain codomain ->
      ternary "Sigma" "variable" variable "domain" domain "codomain" codomain
    -- Table 11.1 (Simple Type Theory)
    C.SequencesPC ty ->
      unaryType "SequencesPC" "type" ty
    C.SeqQTy ty ->
      unaryType "SeqQTy" "type" ty
    C.StreamsPC ty ->
      unaryType "StreamsPC" "type" ty
    C.SeqInfQTy ty ->
      unaryType "SeqInfQTy" "type" ty
    C.ListsPC ty ->
      unaryType "ListsPC" "type" ty
    C.SeqFinQTy ty ->
      unaryType "SeqFinQTy" "type" ty
    C.ConsPC ty ->
      unaryType "ConsPC" "type" ty
    C.Cons headExpr tailExpr ->
      binary "Cons" "head" headExpr "tail" tailExpr
    C.HeadPC ty ->
      unaryType "HeadPC" "type" ty
    C.TailPC ty ->
      unaryType "TailPC" "type" ty
    C.NilPC ty ->
      unaryType "NilPC" "type" ty
    C.List elements ->
      object
        [ "kind" .= ("List" :: String),
          "elements" .= map compactToJson elements
        ]
    C.LenPC ty ->
      unaryType "LenPC" "type" ty
    C.Len expr ->
      unaryExpr "Len" "expr" expr
    C.AppendPC ty ->
      unaryType "AppendPC" "type" ty
    C.NlistsPC ty ->
      unaryType "NlistsPC" "type" ty
    C.SeqNFinQTy elementType lengthExpr ->
      object
        [ "kind" .= ("SeqNFinQTy" :: String),
          "elementType" .= typeToJson elementType,
          "length" .= compactToJson lengthExpr
        ]
    -- Table 13.1 (Simple Type Theory)
    C.Minus expr -> unaryExpr "Minus" "expr" expr
    C.Recip expr -> unaryExpr "Recip" "expr" expr
    C.Frac numerator denominator -> binary "Frac" "numerator" numerator "denominator" denominator
    C.Abs expr -> unaryExpr "Abs" "expr" expr
    C.Sqrt expr -> unaryExpr "Sqrt" "expr" expr
    C.Norm expr -> unaryExpr "Norm" "expr" expr
    C.Sum variable lower upper body ->
      object
        [ "kind" .= ("Sum" :: String),
          "variable" .= compactToJson variable,
          "lower" .= compactToJson lower,
          "upper" .= compactToJson upper,
          "body" .= compactToJson body
        ]
    C.Prod variable lower upper body ->
      object
        [ "kind" .= ("Prod" :: String),
          "variable" .= compactToJson variable,
          "lower" .= compactToJson lower,
          "upper" .= compactToJson upper,
          "body" .= compactToJson body
        ]
    C.Lim variable at body -> ternary "Lim" "variable" variable "at" at "body" body
    C.RightLim variable at body -> ternary "RightLim" "variable" variable "at" at "body" body
    C.LeftLim variable at body -> ternary "LeftLim" "variable" variable "at" at "body" body
    C.LimSeq variable body -> binary "LimSeq" "variable" variable "body" body
    C.Integral lower upper body variable ->
      object
        [ "kind" .= ("Integral" :: String),
          "lower" .= compactToJson lower,
          "upper" .= compactToJson upper,
          "body" .= compactToJson body,
          "variable" .= compactToJson variable
        ]
    -- Table 9 (Monoid Theory in Alonzo)
    C.SetOpPC a b c ->
      ternaryType "SetOpPC" "a" a "b" b "c" c
    C.FunCompPairPC a b c ->
      ternaryType "FunCompPairPC" "a" a "b" b "c" c
    C.FunCompPair f g ->
      binary "FunCompPair" "f" f "g" g
    C.FunAppPairPC a b ->
      binaryType "FunAppPairPC" "a" a "b" b
    -- Table 10 (Monoid Theory in Alonzo)
    C.MONOID carrier operation identity ->
      ternary "MONOID" "carrier" carrier "operation" operation "identity" identity
    C.COM_MONOID carrier operation identity ->
      ternary "COM_MONOID" "carrier" carrier "operation" operation "identity" identity
    C.MON_ACTION monoidCarrier actedCarrier monoidOperation identity action ->
      object
        [ "kind" .= ("MON_ACTION" :: String),
          "monoidCarrier" .= compactToJson monoidCarrier,
          "actedCarrier" .= compactToJson actedCarrier,
          "monoidOperation" .= compactToJson monoidOperation,
          "identity" .= compactToJson identity,
          "action" .= compactToJson action
        ]
    C.MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism ->
      object
        [ "kind" .= ("MON_HOMOM" :: String),
          "sourceCarrier" .= compactToJson sourceCarrier,
          "targetCarrier" .= compactToJson targetCarrier,
          "sourceOperation" .= compactToJson sourceOperation,
          "sourceIdentity" .= compactToJson sourceIdentity,
          "targetOperation" .= compactToJson targetOperation,
          "targetIdentity" .= compactToJson targetIdentity,
          "homomorphism" .= compactToJson homomorphism
        ]
    -- Table 13 (Monoid Theory in Alonzo)
    C.CatApp left right ->
      binary "CatApp" "left" left "right" right
    C.SetCatApp left right ->
      binary "SetCatApp" "left" left "right" right
    C.IterCat variable lower upper body ->
      object
        [ "kind" .= ("IterCat" :: String),
          "variable" .= compactToJson variable,
          "lower" .= compactToJson lower,
          "upper" .= compactToJson upper,
          "body" .= compactToJson body
        ]
  where
    tag kindName =
      object ["kind" .= (kindName :: String)]
    unaryExpr kindName field expr =
      object
        [ "kind" .= (kindName :: String),
          field .= compactToJson expr
        ]
    unaryType kindName field ty =
      object
        [ "kind" .= (kindName :: String),
          field .= typeToJson ty
        ]
    binary kindName field1 expr1 field2 expr2 =
      object
        [ "kind" .= (kindName :: String),
          field1 .= compactToJson expr1,
          field2 .= compactToJson expr2
        ]
    binaryType kindName field1 ty1 field2 ty2 =
      object
        [ "kind" .= (kindName :: String),
          field1 .= typeToJson ty1,
          field2 .= typeToJson ty2
        ]
    ternary kindName field1 expr1 field2 expr2 field3 expr3 =
      object
        [ "kind" .= (kindName :: String),
          field1 .= compactToJson expr1,
          field2 .= compactToJson expr2,
          field3 .= compactToJson expr3
        ]
    ternaryType kindName field1 ty1 field2 ty2 field3 ty3 =
      object
        [ "kind" .= (kindName :: String),
          field1 .= typeToJson ty1,
          field2 .= typeToJson ty2,
          field3 .= typeToJson ty3
        ]
