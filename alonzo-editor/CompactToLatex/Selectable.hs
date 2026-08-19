{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use record patterns" #-}

module CompactToLatex.Selectable where

import qualified CompactNotation as C
import CompactToLatex.Common
import CompactToLatex.Plain
import Data.List (intercalate)

typeToSelectableLatex :: C.Type -> String
typeToSelectableLatex = typeToSelectableLatexAt "root"

typeToSelectableLatexAt :: String -> C.Type -> String
typeToSelectableLatexAt path ty =
  selectable path $
    case ty of
      C.BoolTy ->
        "\\cB"
      C.BaseTy name ->
        "\\cBaseTy {" ++ bold name ++ "}"
      C.FunTy alpha beta ->
        "\\cFunTy {" ++ sub "domain" alpha ++ "} {" ++ sub "codomain" beta ++ "}"
      C.ProdTy alpha beta ->
        "\\cProdTy {" ++ sub "a" alpha ++ "} {" ++ sub "b" beta ++ "}"
      C.SetTy alpha ->
        "\\cSetTy {" ++ sub "element" alpha ++ "}"
      C.TupleTy tys ->
        "\\cTupleTyL {"
          ++ intercalate
            " \\times "
            [typeToSelectableLatexAt (path ++ ".item" ++ show index) component | (index, component) <- zip [(0 :: Int) ..] tys]
          ++ "}"
      C.TyAliasRef name ->
        aliasLatex name
      C.ResolvedTy _ body ->
        typeToSelectableLatexAt path body
  where
    sub name = typeToSelectableLatexAt (path ++ "." ++ name)

compactToSelectableLatex :: C.Expr -> String
compactToSelectableLatex =
  compactToSelectableLatexAt "root"

compactToSelectableLatexAt :: String -> C.Expr -> String
compactToSelectableLatexAt path c =
  selectable path $
    case c of
      C.AliasRef name ->
        aliasLatex name
      C.Var x ty ->
        "\\cVar {" ++ bold x ++ "} {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.Con name ty ->
        "\\cCon {" ++ conNameLatex name ++ "} {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.Eq e1 e2 ->
        "\\cEq {" ++ child "left" e1 ++ "} {" ++ child "right" e2 ++ "}"
      C.FunApp f e ->
        "\\cFunApp {" ++ child "func" f ++ "} {" ++ child "argument" e ++ "}"
      C.FunAbs v body ->
        case v of
          C.Var x ty ->
            "\\cFunAbs {" ++ selectable (path ++ ".argument") (bold x) ++ "} {" ++ typeToSelectableLatexAt (path ++ ".argument.type") ty ++ "} {" ++ child "body" body ++ "}"
          _ -> error "function abstraction must have a variable"
      C.DefDes v body ->
        case v of
          C.Var x ty ->
            "\\cDefDes {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ typeToSelectableLatexAt (path ++ ".variable.type") ty ++ "} {" ++ child "body" body ++ "}"
          _ -> error "definite description must have a variable"
      C.OrdPair e1 e2 ->
        "\\cOrdPair {" ++ child "a" e1 ++ "} {" ++ child "b" e2 ++ "}"
      C.TruePC ->
        "\\cT"
      C.FalsePC ->
        "\\cF"
      C.AndPC ->
        "\\cAndPC"
      C.And e1 e2 ->
        "\\cAnd {" ++ child "a" e1 ++ "} {" ++ child "b" e2 ++ "}"
      C.ImplPC ->
        "\\cImpliesPC"
      C.Impl e1 e2 ->
        "\\cImplies {" ++ child "a" e1 ++ "} {" ++ child "b" e2 ++ "}"
      C.NegPC ->
        "\\cNegPC"
      C.Neg e ->
        "\\cNeg {" ++ child "expr" e ++ "}"
      C.OrPC ->
        "\\cOrPC"
      C.Or e1 e2 ->
        "\\cOr {" ++ child "a" e1 ++ "} {" ++ child "b" e2 ++ "}"
      C.Bin e1 op e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {" ++ selectable (path ++ ".operator") (opToLatex op) ++ "} {" ++ child "right" e2 ++ "}"
      C.Iff e1 e2 ->
        "\\cIff {" ++ child "left" e1 ++ "} {" ++ child "right" e2 ++ "}"
      C.NEq e1 e2 ->
        "\\cNotEq {" ++ child "left" e1 ++ "} {" ++ child "right" e2 ++ "}"
      C.LE e1 e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {\\leq} {" ++ child "right" e2 ++ "}"
      C.GE e1 e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {\\geq} {" ++ child "right" e2 ++ "}"
      C.LT e1 e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {<} {" ++ child "right" e2 ++ "}"
      C.GT e1 e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {>} {" ++ child "right" e2 ++ "}"
      C.Eq2 e1 e2 e3 ->
        "\\cBinB {"
          ++ child "a" e1
          ++ "} {=} {"
          ++ child "b" e2
          ++ "} {=} {"
          ++ child "c" e3
          ++ "}"
      C.Bin2 e1 op1 e2 op2 e3 ->
        "\\cBinB {"
          ++ child "a" e1
          ++ "} {"
          ++ selectable (path ++ ".op1") (opToLatex op1)
          ++ "} {"
          ++ child "b" e2
          ++ "} {"
          ++ selectable (path ++ ".op2") (opToLatex op2)
          ++ "} {"
          ++ child "c" e3
          ++ "}"
      C.Forall v body ->
        case v of
          C.Var x ty ->
            "\\cForall {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ typeToSelectableLatexAt (path ++ ".variable.type") ty ++ "} {" ++ child "body" body ++ "}"
          _ -> error "universal quantifier must have a variable"
      C.Forsome v body ->
        case v of
          C.Var x ty ->
            "\\cForsome {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ typeToSelectableLatexAt (path ++ ".variable.type") ty ++ "} {" ++ child "body" body ++ "}"
          _ -> error "existential quantifier must have a variable"
      C.ForsomeU v body ->
        case v of
          C.Var x ty ->
            "\\cForsomeUnique {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ typeToSelectableLatexAt (path ++ ".variable.type") ty ++ "} {" ++ child "body" body ++ "}"
          _ -> error "unique existential quantifier must have a variable"
      C.BotPC ty ->
        "\\cBotPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.EmpFunPC alpha beta ->
        "\\cEmpFunPC {" ++ typeToSelectableLatexAt (path ++ ".domain") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".codomain") beta ++ "}"
      C.IsDef e ->
        "\\cIsDef {" ++ child "expr" e ++ "}"
      C.IsUndef e ->
        "\\cIsUndef {" ++ child "expr" e ++ "}"
      C.QEq e1 e2 ->
        "\\cQuasiEq {" ++ child "left" e1 ++ "} {" ++ child "right" e2 ++ "}"
      C.NQEq e1 e2 ->
        "\\cNotQuasiEq {" ++ child "left" e1 ++ "} {" ++ child "right" e2 ++ "}"
      C.If cond e1 e2 ->
        "\\cIf {" ++ child "condition" cond ++ "} {" ++ child "thenExpr" e1 ++ "} {" ++ child "elseExpr" e2 ++ "}"
      C.In e set ->
        "\\cIn {" ++ child "element" e ++ "} {" ++ child "set" set ++ "}"
      C.NIn e set ->
        "\\cNotIn {" ++ child "element" e ++ "} {" ++ child "set" set ++ "}"
      C.Set v body ->
        case v of
          C.Var x ty ->
            "\\cSet {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ typeToSelectableLatexAt (path ++ ".variable.type") ty ++ "} {" ++ child "body" body ++ "}"
          _ -> error "set comprehension must take in a variable first"
      C.EmpSetPC ty ->
        "\\cEmpSetPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.EmpSetAltPC ty ->
        "\\cEmpSetAltPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.UnivSetPC ty ->
        "\\cUnivSetPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.FinSetPC n ty ->
        "\\cFinSet {" ++ show n ++ "} {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.FinSet es ->
        "\\cFinSetL {" ++ commaList [compactToSelectableLatexAt (path ++ ".item" ++ show index) e | (index, e) <- zip [(0 :: Int) ..] es] ++ "}"
      C.SubseteqPC ty ->
        "\\cSubseteqPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.SubsetLE e1 e2 ->
        "\\cSubseteq {" ++ child "left" e1 ++ "} {" ++ child "right" e2 ++ "}"
      C.SubsetGE e1 e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {\\supseteq} {" ++ child "right" e2 ++ "}"
      C.SubsetLT e1 e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {\\subset} {" ++ child "right" e2 ++ "}"
      C.SubsetGT e1 e2 ->
        "\\cBin {" ++ child "left" e1 ++ "} {\\supset} {" ++ child "right" e2 ++ "}"
      C.UnionPC ty ->
        "\\cUnionPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.IntersPC ty ->
        "\\cIntersPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.ComplPC ty ->
        "\\cComplPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.Compl e ->
        "\\cCompl {" ++ child "expr" e ++ "}"
      C.SetDiffPC ty ->
        "\\cSetDiffPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.Tuple es ->
        "\\cTupleL {" ++ commaList [compactToSelectableLatexAt (path ++ ".item" ++ show index) e | (index, e) <- zip [(0 :: Int) ..] es] ++ "}"
      C.FstPC alpha beta ->
        "\\cFstPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.SndPC alpha beta ->
        "\\cSndPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.IdFunPC ty ->
        "\\cIdFunPC {" ++ typeToSelectableLatexAt (path ++ ".type") ty ++ "}"
      C.DomPC alpha beta ->
        "\\cDomPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.RanPC alpha beta ->
        "\\cRanPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.SubfuneqPC alpha beta ->
        "\\cSubfuneqPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.SubfunLE f g ->
        "\\cBin {" ++ child "left" f ++ "} {\\sqsubseteq} {" ++ child "right" g ++ "}"
      C.SubfunGE f g ->
        "\\cBin {" ++ child "left" f ++ "} {\\sqsupseteq} {" ++ child "right" g ++ "}"
      C.SubfunLT f g ->
        "\\cBin {" ++ child "left" f ++ "} {\\sqsubset} {" ++ child "right" g ++ "}"
      C.SubfunGT f g ->
        "\\cBin {" ++ child "left" f ++ "} {\\sqsupset} {" ++ child "right" g ++ "}"
      C.FunCompPC alpha beta gamma ->
        "\\cFunCompPC {"
          ++ typeToSelectableLatexAt (path ++ ".a") alpha
          ++ "} {"
          ++ typeToSelectableLatexAt (path ++ ".b") beta
          ++ "} {"
          ++ typeToSelectableLatexAt (path ++ ".c") gamma
          ++ "}"
      C.FunComp f g ->
        "\\cFunComp {" ++ child "f" f ++ "} {" ++ child "g" g ++ "}"
      C.RestrictPC alpha beta ->
        "\\cRestrictPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.Restrict f set ->
        "\\cRestrict {" ++ child "func" f ++ "} {" ++ child "set" set ++ "}"
      C.TOTAL f ->
        "\\cTotal {" ++ child "expr" f ++ "}"
      C.TOTAL2 f ->
        "\\cTotalB {" ++ child "expr" f ++ "}"
      C.SURJ f ->
        "\\cSurj {" ++ child "expr" f ++ "}"
      C.SURJ2 f ->
        "\\cSurjB {" ++ child "expr" f ++ "}"
      C.INJ f ->
        "\\cInj {" ++ child "expr" f ++ "}"
      C.INJ2 f ->
        "\\cInjB {" ++ child "expr" f ++ "}"
      C.BIJ f ->
        "\\cBij {" ++ child "expr" f ++ "}"
      C.DISTINCT es ->
        "\\cDistinctL {" ++ commaList [compactToSelectableLatexAt (path ++ ".item" ++ show index) e | (index, e) <- zip [(0 :: Int) ..] es] ++ "}"
      C.FunAbsQTy v q body ->
        case v of
          C.Var x _ ->
            "\\cFunAbsQTy {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ child "quasitype" q ++ "} {" ++ child "body" body ++ "}"
          _ -> error "quantified function abstraction must have a variable"
      C.ForallQTy v q body ->
        case v of
          C.Var x _ ->
            "\\cForallQTy {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ child "quasitype" q ++ "} {" ++ child "body" body ++ "}"
          _ -> error "quantified universal quantifier must have a variable"
      C.ForsomeQTy v q body ->
        case v of
          C.Var x _ ->
            "\\cForsomeQTy {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ child "quasitype" q ++ "} {" ++ child "body" body ++ "}"
          _ -> error "quantified existential quantifier must have a variable"
      C.DefDesQTy v q body ->
        case v of
          C.Var x _ ->
            "\\cDefDesQTy {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ child "quasitype" q ++ "} {" ++ child "body" body ++ "}"
          _ -> error "quantified defined-in must have a variable"
      C.IsDefInQTy e q ->
        "\\cIsDefInQTy {" ++ child "expr" e ++ "} {" ++ child "quasitype" q ++ "}"
      C.IsUndefInQTy e q ->
        "\\cIsUndefInQTy {" ++ child "expr" e ++ "} {" ++ child "quasitype" q ++ "}"
      C.FunQTyPC alpha beta ->
        "\\cFunQTyPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.ProdQTyPC alpha beta ->
        "\\cProdQTyPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.SetQTy q ->
        "\\cSetQTy {" ++ child "quasitype" q ++ "}"
      C.FunQTyQQ q r ->
        "\\cFunQTy {" ++ child "domain" q ++ "} {" ++ child "codomain" r ++ "}"
      C.FunQTyTQ alpha q ->
        "\\cFunQTy {" ++ typeToSelectableLatexAt (path ++ ".domain") alpha ++ "} {" ++ child "codomain" q ++ "}"
      C.FunQTyQT q beta ->
        "\\cFunQTy {" ++ child "domain" q ++ "} {" ++ typeToSelectableLatexAt (path ++ ".codomain") beta ++ "}"
      C.ProdQTyQQ q r ->
        "\\cProdQTy {" ++ child "a" q ++ "} {" ++ child "b" r ++ "}"
      C.ProdQTyTQ alpha q ->
        "\\cProdQTy {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ child "b" q ++ "}"
      C.ProdQTyQT q beta ->
        "\\cProdQTy {" ++ child "a" q ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.TOTAL_ON f q r ->
        "\\cTotalOn {"
          ++ child "func" f
          ++ "} {"
          ++ child "domain" q
          ++ "} {"
          ++ child "codomain" r
          ++ "}"
      C.TOTAL_ON2 f q r s ->
        "\\cTotalOnB {"
          ++ child "func" f
          ++ "} {"
          ++ child "domain1" q
          ++ "} {"
          ++ child "domain2" r
          ++ "} {"
          ++ child "codomain" s
          ++ "}"
      C.SURJ_ON f q r ->
        "\\cSurjOn {"
          ++ child "func" f
          ++ "} {"
          ++ child "domain" q
          ++ "} {"
          ++ child "codomain" r
          ++ "}"
      C.SURJ_ON2 f q r s ->
        "\\cSurjOnB {"
          ++ child "func" f
          ++ "} {"
          ++ child "domain1" q
          ++ "} {"
          ++ child "domain2" r
          ++ "} {"
          ++ child "codomain" s
          ++ "}"
      C.INJ_ON f q ->
        "\\cInjOn {" ++ child "func" f ++ "} {" ++ child "domain" q ++ "}"
      C.INJ_ON2 f q r ->
        "\\cInjOnB {"
          ++ child "func" f
          ++ "} {"
          ++ child "domain1" q
          ++ "} {"
          ++ child "domain2" r
          ++ "}"
      C.BIJ_ON f q r ->
        "\\cBijOn {"
          ++ child "func" f
          ++ "} {"
          ++ child "domain" q
          ++ "} {"
          ++ child "codomain" r
          ++ "}"
      C.INF q ->
        "\\cInf {" ++ child "quasitype" q ++ "}"
      C.FIN q ->
        "\\cFin {" ++ child "quasitype" q ++ "}"
      C.COUNT q ->
        "\\cCount {" ++ child "quasitype" q ++ "}"
      -- Table 6.10 (Simple Type Theory)
      C.PiPC alpha beta ->
        "\\cPiPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.Pi v q r ->
        case v of
          C.Var x _ ->
            "\\cPi {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ child "domain" q ++ "} {" ++ child "codomain" r ++ "}"
          _ -> error "Pi quasitype must have a variable"
      C.SigmaPC alpha beta ->
        "\\cSigmaPC {" ++ typeToSelectableLatexAt (path ++ ".a") alpha ++ "} {" ++ typeToSelectableLatexAt (path ++ ".b") beta ++ "}"
      C.Sigma v q r ->
        case v of
          C.Var x _ ->
            "\\cSigma {" ++ selectable (path ++ ".variable") (bold x) ++ "} {" ++ child "domain" q ++ "} {" ++ child "codomain" r ++ "}"
          _ -> error "Sigma quasitype must have a variable"
      -- Table 11.1 (Simple Type Theory)
      C.SequencesPC beta ->
        fixedIndexType "\\cSequencesPC" beta
      C.SeqQTy beta ->
        "\\cSeqQTy {" ++ typeToSelectableLatexAt (path ++ ".type") beta ++ "}"
      C.StreamsPC beta ->
        fixedIndexType "\\cStreamsPC" beta
      C.SeqInfQTy beta ->
        "\\cSeqInfQTy {" ++ typeToSelectableLatexAt (path ++ ".type") beta ++ "}"
      C.ListsPC beta ->
        fixedIndexType "\\cListsPC" beta
      C.SeqFinQTy beta ->
        "\\cSeqFinQTy {" ++ typeToSelectableLatexAt (path ++ ".type") beta ++ "}"
      C.ConsPC beta ->
        fixedIndexType "\\cConsPC" beta
      C.Cons headExpr tailExpr ->
        "\\cCons {" ++ child "head" headExpr ++ "} {" ++ child "tail" tailExpr ++ "}"
      C.HeadPC beta ->
        fixedIndexType "\\cHdPC" beta
      C.TailPC beta ->
        fixedIndexType "\\cTlPC" beta
      C.NilPC beta ->
        fixedIndexType "\\cNilPC" beta
      C.List elements ->
        "\\cListL {" ++ commaList [compactToSelectableLatexAt (path ++ ".item" ++ show index) element | (index, element) <- zip [(0 :: Int) ..] elements] ++ "}"
      C.LenPC beta ->
        fixedIndexType "\\cLenPC" beta
      C.Len expr ->
        "\\cLen {" ++ child "expr" expr ++ "}"
      C.AppendPC beta ->
        fixedIndexType "\\cAppendPC" beta
      C.NlistsPC beta ->
        fixedIndexType "\\cNlistsPC" beta
      C.SeqNFinQTy beta lengthExpr ->
        "\\cSeqNFinQTy {" ++ typeToSelectableLatexAt (path ++ ".elementType") beta ++ "} {" ++ child "length" lengthExpr ++ "}"
      -- Table 13.1 (Simple Type Theory)
      C.Minus expr ->
        "\\cMinus {" ++ child "expr" expr ++ "}"
      C.Recip expr ->
        "\\cRecip {" ++ child "expr" expr ++ "}"
      C.Frac numerator denominator ->
        "\\cFrac {" ++ child "numerator" numerator ++ "} {" ++ child "denominator" denominator ++ "}"
      C.Abs expr ->
        "\\cAbs {" ++ child "expr" expr ++ "}"
      C.Sqrt expr ->
        "\\cSqrt {" ++ child "expr" expr ++ "}"
      C.Norm expr ->
        "\\cNorm {" ++ child "expr" expr ++ "}"
      C.Sum variable lower upper body ->
        binder4 "\\cSum" variable lower upper body
      C.Prod variable lower upper body ->
        binder4 "\\cProd" variable lower upper body
      C.Lim variable at body ->
        binder3 "\\cLim" variable at body
      C.RightLim variable at body ->
        binder3 "\\cRightLim" variable at body
      C.LeftLim variable at body ->
        binder3 "\\cLeftLim" variable at body
      C.LimSeq variable body ->
        case variable of
          C.Var name _ -> "\\cLimSeq {" ++ selectable (path ++ ".variable") (bold name) ++ "} {" ++ child "body" body ++ "}"
          _ -> error "LimSeq must have a variable"
      C.Integral lower upper body variable ->
        case variable of
          C.Var name _ -> "\\cIntegral {" ++ child "lower" lower ++ "} {" ++ child "upper" upper ++ "} {" ++ child "body" body ++ "} {" ++ selectable (path ++ ".variable") (bold name) ++ "}"
          _ -> error "Integral must have a variable"
      -- Table 9 (Monoid Theory in Alonzo)
      C.SetOpPC alpha beta gamma ->
        "\\cSetOpPC {\\textsf{set-op}} {"
          ++ typeToSelectableLatexAt (path ++ ".a") alpha
          ++ "} {"
          ++ typeToSelectableLatexAt (path ++ ".b") beta
          ++ "} {"
          ++ typeToSelectableLatexAt (path ++ ".c") gamma
          ++ "}"
      C.FunCompPairPC alpha beta gamma ->
        "\\cFunCompPairPC {"
          ++ typeToSelectableLatexAt (path ++ ".a") alpha
          ++ "} {"
          ++ typeToSelectableLatexAt (path ++ ".b") beta
          ++ "} {"
          ++ typeToSelectableLatexAt (path ++ ".c") gamma
          ++ "}"
      C.FunCompPair f g ->
        "\\cFunComp {" ++ child "f" f ++ "} {" ++ child "g" g ++ "}"
      C.FunAppPairPC alpha beta ->
        "\\cFunAppPairPC {"
          ++ typeToSelectableLatexAt (path ++ ".a") alpha
          ++ "} {"
          ++ typeToSelectableLatexAt (path ++ ".b") beta
          ++ "}"
      -- Table 10 (Monoid Theory in Alonzo)
      C.MONOID carrier operation identity ->
        "\\cMonoid {" ++ child "carrier" carrier ++ "} {" ++ child "operation" operation ++ "} {" ++ child "identity" identity ++ "}"
      C.COM_MONOID carrier operation identity ->
        "\\cComMonoid {" ++ child "carrier" carrier ++ "} {" ++ child "operation" operation ++ "} {" ++ child "identity" identity ++ "}"
      C.MON_ACTION monoidCarrier actedCarrier monoidOperation identity action ->
        "\\cMonAction {"
          ++ child "monoidCarrier" monoidCarrier
          ++ "} {"
          ++ child "actedCarrier" actedCarrier
          ++ "} {"
          ++ child "monoidOperation" monoidOperation
          ++ "} {"
          ++ child "identity" identity
          ++ "} {"
          ++ child "action" action
          ++ "}"
      C.MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism ->
        "\\cMonHomom {"
          ++ child "sourceCarrier" sourceCarrier
          ++ "} {"
          ++ child "targetCarrier" targetCarrier
          ++ "} {"
          ++ child "sourceOperation" sourceOperation
          ++ "} {"
          ++ child "sourceIdentity" sourceIdentity
          ++ "} {"
          ++ child "targetOperation" targetOperation
          ++ "} {"
          ++ child "targetIdentity" targetIdentity
          ++ "} {"
          ++ child "homomorphism" homomorphism
          ++ "}"
      -- Table 13 (Monoid Theory in Alonzo)
      C.CatApp left right ->
        "\\cCatApp {" ++ child "left" left ++ "} {" ++ child "right" right ++ "}"
      C.SetCatApp left right ->
        "\\cSetCatApp {" ++ child "left" left ++ "} {" ++ child "right" right ++ "}"
      C.IterCat variable lower upper body ->
        binder4 "\\cIterCat" variable lower upper body
  where
    child name = compactToSelectableLatexAt (path ++ "." ++ name)
    fixedIndexType macro beta = macro ++ " {" ++ typeToLatex (C.BaseTy "R") ++ "} {" ++ typeToSelectableLatexAt (path ++ ".type") beta ++ "}"
    binder3 macro variable middle body =
      case variable of
        C.Var name _ -> macro ++ " {" ++ selectable (path ++ ".variable") (bold name) ++ "} {" ++ child "at" middle ++ "} {" ++ child "body" body ++ "}"
        _ -> error "real-number binder notation must have a variable"
    binder4 macro variable lower upper body =
      case variable of
        C.Var name _ -> macro ++ " {" ++ selectable (path ++ ".variable") (bold name) ++ "} {" ++ child "lower" lower ++ "} {" ++ child "upper" upper ++ "} {" ++ child "body" body ++ "}"
        _ -> error "real-number binder notation must have a variable"
