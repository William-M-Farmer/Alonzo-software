{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use record patterns" #-}

module CompactToLatex.Plain where

import qualified CompactNotation as C
import CompactToLatex.Common
import Data.List (intercalate)

toLatex :: C.Expr -> String
toLatex = compactToLatex

compactToLatex :: C.Expr -> String
compactToLatex c =
  case c of
    C.AliasRef name ->
      aliasLatex name
    C.Var x ty ->
      "\\cVar {" ++ bold x ++ "} {" ++ typeToLatex ty ++ "}"
    C.Con name ty ->
      "\\cCon {" ++ conNameLatex name ++ "} {" ++ typeToLatex ty ++ "}"
    C.Eq e1 e2 ->
      "\\cEq {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.FunApp f e ->
      "\\cFunApp {" ++ compactToLatex f ++ "} {" ++ compactToLatex e ++ "}"
    C.FunAbs v body ->
      case v of
        C.Var x ty ->
          "\\cFunAbs {" ++ bold x ++ "} {" ++ typeToLatex ty ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "function abstraction must have a variable"
    C.DefDes v body ->
      case v of
        C.Var x ty ->
          "\\cDefDes {" ++ bold x ++ "} {" ++ typeToLatex ty ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "definite description must have a variable"
    C.OrdPair e1 e2 ->
      "\\cOrdPair {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.TruePC ->
      "\\cT"
    C.FalsePC ->
      "\\cF"
    C.AndPC ->
      "\\cAndPC"
    C.And e1 e2 ->
      "\\cAnd {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.ImplPC ->
      "\\cImpliesPC"
    C.Impl e1 e2 ->
      "\\cImplies {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.NegPC ->
      "\\cNegPC"
    C.Neg e ->
      "\\cNeg {" ++ compactToLatex e ++ "}"
    C.OrPC ->
      "\\cOrPC"
    C.Or e1 e2 ->
      "\\cOr {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.Bin e1 op e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {" ++ opToLatex op ++ "} {" ++ compactToLatex e2 ++ "}"
    C.Iff e1 e2 ->
      "\\cIff {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.NEq e1 e2 ->
      "\\cNotEq {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.LE e1 e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {\\leq} {" ++ compactToLatex e2 ++ "}"
    C.GE e1 e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {\\geq} {" ++ compactToLatex e2 ++ "}"
    C.LT e1 e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {<} {" ++ compactToLatex e2 ++ "}"
    C.GT e1 e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {>} {" ++ compactToLatex e2 ++ "}"
    C.Eq2 e1 e2 e3 ->
      "\\cBinB {"
        ++ compactToLatex e1
        ++ "} {=} {"
        ++ compactToLatex e2
        ++ "} {=} {"
        ++ compactToLatex e3
        ++ "}"
    C.Bin2 e1 op1 e2 op2 e3 ->
      "\\cBinB {"
        ++ compactToLatex e1
        ++ "} {"
        ++ opToLatex op1
        ++ "} {"
        ++ compactToLatex e2
        ++ "} {"
        ++ opToLatex op2
        ++ "} {"
        ++ compactToLatex e3
        ++ "}"
    C.Forall v body ->
      case v of
        C.Var x ty ->
          "\\cForall {" ++ bold x ++ "} {" ++ typeToLatex ty ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "universal quantifier must have a variable"
    C.Forsome v body ->
      case v of
        C.Var x ty ->
          "\\cForsome {" ++ bold x ++ "} {" ++ typeToLatex ty ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "existential quantifier must have a variable"
    C.ForsomeU v body ->
      case v of
        C.Var x ty ->
          "\\cForsomeUnique {" ++ bold x ++ "} {" ++ typeToLatex ty ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "unique existential quantifier must have a variable"
    C.BotPC ty ->
      "\\cBotPC {" ++ typeToLatex ty ++ "}"
    C.EmpFunPC alpha beta ->
      "\\cEmpFunPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.IsDef e ->
      "\\cIsDef {" ++ compactToLatex e ++ "}"
    C.IsUndef e ->
      "\\cIsUndef {" ++ compactToLatex e ++ "}"
    C.QEq e1 e2 ->
      "\\cQuasiEq {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.NQEq e1 e2 ->
      "\\cNotQuasiEq {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.If cond e1 e2 ->
      "\\cIf {" ++ compactToLatex cond ++ "} {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.In e set ->
      "\\cIn {" ++ compactToLatex e ++ "} {" ++ compactToLatex set ++ "}"
    C.NIn e set ->
      "\\cNotIn {" ++ compactToLatex e ++ "} {" ++ compactToLatex set ++ "}"
    C.Set v body ->
      case v of
        C.Var x ty ->
          "\\cSet {" ++ bold x ++ "} {" ++ typeToLatex ty ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "set comprehension must take in a variable first"
    C.EmpSetPC ty ->
      "\\cEmpSetPC {" ++ typeToLatex ty ++ "}"
    C.EmpSetAltPC ty ->
      "\\cEmpSetAltPC {" ++ typeToLatex ty ++ "}"
    C.UnivSetPC ty ->
      "\\cUnivSetPC {" ++ typeToLatex ty ++ "}"
    C.FinSetPC n ty ->
      "\\cFinSet {" ++ show n ++ "} {" ++ typeToLatex ty ++ "}"
    C.FinSet es ->
      "\\cFinSetL {" ++ commaList (map compactToLatex es) ++ "}"
    C.SubseteqPC ty ->
      "\\cSubseteqPC {" ++ typeToLatex ty ++ "}"
    C.SubsetLE e1 e2 ->
      "\\cSubseteq {" ++ compactToLatex e1 ++ "} {" ++ compactToLatex e2 ++ "}"
    C.SubsetGE e1 e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {\\supseteq} {" ++ compactToLatex e2 ++ "}"
    C.SubsetLT e1 e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {\\subset} {" ++ compactToLatex e2 ++ "}"
    C.SubsetGT e1 e2 ->
      "\\cBin {" ++ compactToLatex e1 ++ "} {\\supset} {" ++ compactToLatex e2 ++ "}"
    C.UnionPC ty ->
      "\\cUnionPC {" ++ typeToLatex ty ++ "}"
    C.IntersPC ty ->
      "\\cIntersPC {" ++ typeToLatex ty ++ "}"
    C.ComplPC ty ->
      "\\cComplPC {" ++ typeToLatex ty ++ "}"
    C.Compl e ->
      "\\cCompl {" ++ compactToLatex e ++ "}"
    C.SetDiffPC ty ->
      "\\cSetDiffPC {" ++ typeToLatex ty ++ "}"
    C.Tuple es ->
      "\\cTupleL {" ++ commaList (map compactToLatex es) ++ "}"
    C.FstPC alpha beta ->
      "\\cFstPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.SndPC alpha beta ->
      "\\cSndPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.IdFunPC ty ->
      "\\cIdFunPC {" ++ typeToLatex ty ++ "}"
    C.DomPC alpha beta ->
      "\\cDomPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.RanPC alpha beta ->
      "\\cRanPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.SubfuneqPC alpha beta ->
      "\\cSubfuneqPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.SubfunLE f g ->
      "\\cBin {" ++ compactToLatex f ++ "} {\\sqsubseteq} {" ++ compactToLatex g ++ "}"
    C.SubfunGE f g ->
      "\\cBin {" ++ compactToLatex f ++ "} {\\sqsupseteq} {" ++ compactToLatex g ++ "}"
    C.SubfunLT f g ->
      "\\cBin {" ++ compactToLatex f ++ "} {\\sqsubset} {" ++ compactToLatex g ++ "}"
    C.SubfunGT f g ->
      "\\cBin {" ++ compactToLatex f ++ "} {\\sqsupset} {" ++ compactToLatex g ++ "}"
    C.FunCompPC alpha beta gamma ->
      "\\cFunCompPC {"
        ++ typeToLatex alpha
        ++ "} {"
        ++ typeToLatex beta
        ++ "} {"
        ++ typeToLatex gamma
        ++ "}"
    C.FunComp f g ->
      "\\cFunComp {" ++ compactToLatex f ++ "} {" ++ compactToLatex g ++ "}"
    C.RestrictPC alpha beta ->
      "\\cRestrictPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.Restrict f set ->
      "\\cRestrict {" ++ compactToLatex f ++ "} {" ++ compactToLatex set ++ "}"
    C.TOTAL f ->
      "\\cTotal {" ++ compactToLatex f ++ "}"
    C.TOTAL2 f ->
      "\\cTotalB {" ++ compactToLatex f ++ "}"
    C.SURJ f ->
      "\\cSurj {" ++ compactToLatex f ++ "}"
    C.SURJ2 f ->
      "\\cSurjB {" ++ compactToLatex f ++ "}"
    C.INJ f ->
      "\\cInj {" ++ compactToLatex f ++ "}"
    C.INJ2 f ->
      "\\cInjB {" ++ compactToLatex f ++ "}"
    C.BIJ f ->
      "\\cBij {" ++ compactToLatex f ++ "}"
    C.DISTINCT es ->
      "\\cDistinctL {" ++ commaList (map compactToLatex es) ++ "}"
    C.FunAbsQTy v q body ->
      case v of
        C.Var x _ ->
          "\\cFunAbsQTy {" ++ bold x ++ "} {" ++ compactToLatex q ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "quantified function abstraction must have a variable"
    C.ForallQTy v q body ->
      case v of
        C.Var x _ ->
          "\\cForallQTy {" ++ bold x ++ "} {" ++ compactToLatex q ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "quantified universal quantifier must have a variable"
    C.ForsomeQTy v q body ->
      case v of
        C.Var x _ ->
          "\\cForsomeQTy {" ++ bold x ++ "} {" ++ compactToLatex q ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "quantified existential quantifier must have a variable"
    C.DefDesQTy v q body ->
      case v of
        C.Var x _ ->
          "\\cDefDesQTy {" ++ bold x ++ "} {" ++ compactToLatex q ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "quantified defined-in must have a variable"
    C.IsDefInQTy e q ->
      "\\cIsDefInQTy {" ++ compactToLatex e ++ "} {" ++ compactToLatex q ++ "}"
    C.IsUndefInQTy e q ->
      "\\cIsUndefInQTy {" ++ compactToLatex e ++ "} {" ++ compactToLatex q ++ "}"
    C.FunQTyPC alpha beta ->
      "\\cFunQTyPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.ProdQTyPC alpha beta ->
      "\\cProdQTyPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.SetQTy q ->
      "\\cSetQTy {" ++ compactToLatex q ++ "}"
    C.FunQTyQQ q r ->
      "\\cFunQTy {" ++ compactToLatex q ++ "} {" ++ compactToLatex r ++ "}"
    C.FunQTyTQ alpha q ->
      "\\cFunQTy {" ++ typeToLatex alpha ++ "} {" ++ compactToLatex q ++ "}"
    C.FunQTyQT q beta ->
      "\\cFunQTy {" ++ compactToLatex q ++ "} {" ++ typeToLatex beta ++ "}"
    C.ProdQTyQQ q r ->
      "\\cProdQTy {" ++ compactToLatex q ++ "} {" ++ compactToLatex r ++ "}"
    C.ProdQTyTQ alpha q ->
      "\\cProdQTy {" ++ typeToLatex alpha ++ "} {" ++ compactToLatex q ++ "}"
    C.ProdQTyQT q beta ->
      "\\cProdQTy {" ++ compactToLatex q ++ "} {" ++ typeToLatex beta ++ "}"
    C.TOTAL_ON f q r ->
      "\\cTotalOn {"
        ++ compactToLatex f
        ++ "} {"
        ++ compactToLatex q
        ++ "} {"
        ++ compactToLatex r
        ++ "}"
    C.TOTAL_ON2 f q r s ->
      "\\cTotalOnB {"
        ++ compactToLatex f
        ++ "} {"
        ++ compactToLatex q
        ++ "} {"
        ++ compactToLatex r
        ++ "} {"
        ++ compactToLatex s
        ++ "}"
    C.SURJ_ON f q r ->
      "\\cSurjOn {"
        ++ compactToLatex f
        ++ "} {"
        ++ compactToLatex q
        ++ "} {"
        ++ compactToLatex r
        ++ "}"
    C.SURJ_ON2 f q r s ->
      "\\cSurjOnB {"
        ++ compactToLatex f
        ++ "} {"
        ++ compactToLatex q
        ++ "} {"
        ++ compactToLatex r
        ++ "} {"
        ++ compactToLatex s
        ++ "}"
    C.INJ_ON f q ->
      "\\cInjOn {" ++ compactToLatex f ++ "} {" ++ compactToLatex q ++ "}"
    C.INJ_ON2 f q r ->
      "\\cInjOnB {"
        ++ compactToLatex f
        ++ "} {"
        ++ compactToLatex q
        ++ "} {"
        ++ compactToLatex r
        ++ "}"
    C.BIJ_ON f q r ->
      "\\cBijOn {"
        ++ compactToLatex f
        ++ "} {"
        ++ compactToLatex q
        ++ "} {"
        ++ compactToLatex r
        ++ "}"
    C.INF q ->
      "\\cInf {" ++ compactToLatex q ++ "}"
    C.FIN q ->
      "\\cFin {" ++ compactToLatex q ++ "}"
    C.COUNT q ->
      "\\cCount {" ++ compactToLatex q ++ "}"
    -- Table 6.10 (Simple Type Theory)
    C.PiPC alpha beta ->
      "\\cPiPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.Pi v q r ->
      case v of
        C.Var x _ ->
          "\\cPi {" ++ bold x ++ "} {" ++ compactToLatex q ++ "} {" ++ compactToLatex r ++ "}"
        _ -> error "Pi quasitype must have a variable"
    C.SigmaPC alpha beta ->
      "\\cSigmaPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.Sigma v q r ->
      case v of
        C.Var x _ ->
          "\\cSigma {" ++ bold x ++ "} {" ++ compactToLatex q ++ "} {" ++ compactToLatex r ++ "}"
        _ -> error "Sigma quasitype must have a variable"
    -- Table 11.1 (Simple Type Theory)
    C.SequencesPC beta ->
      "\\cSequencesPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.SeqQTy beta ->
      "\\cSeqQTy {" ++ typeToLatex beta ++ "}"
    C.StreamsPC beta ->
      "\\cStreamsPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.SeqInfQTy beta ->
      "\\cSeqInfQTy {" ++ typeToLatex beta ++ "}"
    C.ListsPC beta ->
      "\\cListsPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.SeqFinQTy beta ->
      "\\cSeqFinQTy {" ++ typeToLatex beta ++ "}"
    C.ConsPC beta ->
      "\\cConsPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.Cons headExpr tailExpr ->
      "\\cCons {" ++ compactToLatex headExpr ++ "} {" ++ compactToLatex tailExpr ++ "}"
    C.HeadPC beta ->
      "\\cHdPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.TailPC beta ->
      "\\cTlPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.NilPC beta ->
      "\\cNilPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.List elements ->
      "\\cListL {" ++ commaList (map compactToLatex elements) ++ "}"
    C.LenPC beta ->
      "\\cLenPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.Len expr ->
      "\\cLen {" ++ compactToLatex expr ++ "}"
    C.AppendPC beta ->
      "\\cAppendPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.NlistsPC beta ->
      "\\cNlistsPC {" ++ typeToLatex sequenceIndexType ++ "} {" ++ typeToLatex beta ++ "}"
    C.SeqNFinQTy beta lengthExpr ->
      "\\cSeqNFinQTy {" ++ typeToLatex beta ++ "} {" ++ compactToLatex lengthExpr ++ "}"
    -- Table 13.1 (Simple Type Theory)
    C.Minus expr ->
      "\\cMinus {" ++ compactToLatex expr ++ "}"
    C.Recip expr ->
      "\\cRecip {" ++ compactToLatex expr ++ "}"
    C.Frac numerator denominator ->
      "\\cFrac {" ++ compactToLatex numerator ++ "} {" ++ compactToLatex denominator ++ "}"
    C.Abs expr ->
      "\\cAbs {" ++ compactToLatex expr ++ "}"
    C.Sqrt expr ->
      "\\cSqrt {" ++ compactToLatex expr ++ "}"
    C.Norm expr ->
      "\\cNorm {" ++ compactToLatex expr ++ "}"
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
        C.Var name _ -> "\\cLimSeq {" ++ bold name ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "LimSeq must have a variable"
    C.Integral lower upper body variable ->
      case variable of
        C.Var name _ -> "\\cIntegral {" ++ compactToLatex lower ++ "} {" ++ compactToLatex upper ++ "} {" ++ compactToLatex body ++ "} {" ++ bold name ++ "}"
        _ -> error "Integral must have a variable"
    -- Table 9 (Monoid Theory in Alonzo)
    C.SetOpPC alpha beta gamma ->
      "\\cSetOpPC {\\textsf{set-op}} {"
        ++ typeToLatex alpha
        ++ "} {"
        ++ typeToLatex beta
        ++ "} {"
        ++ typeToLatex gamma
        ++ "}"
    C.FunCompPairPC alpha beta gamma ->
      "\\cFunCompPairPC {"
        ++ typeToLatex alpha
        ++ "} {"
        ++ typeToLatex beta
        ++ "} {"
        ++ typeToLatex gamma
        ++ "}"
    C.FunCompPair f g ->
      "\\cFunComp {" ++ compactToLatex f ++ "} {" ++ compactToLatex g ++ "}"
    C.FunAppPairPC alpha beta ->
      "\\cFunAppPairPC {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    -- Table 10 (Monoid Theory in Alonzo)
    C.MONOID carrier operation identity ->
      "\\cMonoid {" ++ compactToLatex carrier ++ "} {" ++ compactToLatex operation ++ "} {" ++ compactToLatex identity ++ "}"
    C.COM_MONOID carrier operation identity ->
      "\\cComMonoid {" ++ compactToLatex carrier ++ "} {" ++ compactToLatex operation ++ "} {" ++ compactToLatex identity ++ "}"
    C.MON_ACTION monoidCarrier actedCarrier monoidOperation identity action ->
      "\\cMonAction {"
        ++ compactToLatex monoidCarrier
        ++ "} {"
        ++ compactToLatex actedCarrier
        ++ "} {"
        ++ compactToLatex monoidOperation
        ++ "} {"
        ++ compactToLatex identity
        ++ "} {"
        ++ compactToLatex action
        ++ "}"
    C.MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism ->
      "\\cMonHomom {"
        ++ compactToLatex sourceCarrier
        ++ "} {"
        ++ compactToLatex targetCarrier
        ++ "} {"
        ++ compactToLatex sourceOperation
        ++ "} {"
        ++ compactToLatex sourceIdentity
        ++ "} {"
        ++ compactToLatex targetOperation
        ++ "} {"
        ++ compactToLatex targetIdentity
        ++ "} {"
        ++ compactToLatex homomorphism
        ++ "}"
    -- Table 13 (Monoid Theory in Alonzo)
    C.CatApp left right ->
      "\\cCatApp {" ++ compactToLatex left ++ "} {" ++ compactToLatex right ++ "}"
    C.SetCatApp left right ->
      "\\cSetCatApp {" ++ compactToLatex left ++ "} {" ++ compactToLatex right ++ "}"
    C.IterCat variable lower upper body ->
      binder4 "\\cIterCat" variable lower upper body
  where
    sequenceIndexType = C.BaseTy "R"
    binder3 macro variable middle body =
      case variable of
        C.Var name _ -> macro ++ " {" ++ bold name ++ "} {" ++ compactToLatex middle ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "real-number binder notation must have a variable"
    binder4 macro variable lower upper body =
      case variable of
        C.Var name _ -> macro ++ " {" ++ bold name ++ "} {" ++ compactToLatex lower ++ "} {" ++ compactToLatex upper ++ "} {" ++ compactToLatex body ++ "}"
        _ -> error "real-number binder notation must have a variable"

typeToLatex :: C.Type -> String
typeToLatex ty =
  case ty of
    C.BoolTy ->
      "\\cB"
    C.BaseTy name ->
      "\\cBaseTy {" ++ bold name ++ "}"
    C.FunTy alpha beta ->
      "\\cFunTy {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.ProdTy alpha beta ->
      "\\cProdTy {" ++ typeToLatex alpha ++ "} {" ++ typeToLatex beta ++ "}"
    C.SetTy alpha ->
      "\\cSetTy {" ++ typeToLatex alpha ++ "}"
    C.TupleTy tys ->
      "\\cTupleTyL {" ++ intercalate " \\times " (map typeToLatex tys) ++ "}"
    C.TyAliasRef name ->
      aliasLatex name
    C.ResolvedTy _ body ->
      typeToLatex body

setTypeToLatex :: C.Type -> String
setTypeToLatex ty =
  case ty of
    C.SetTy alpha ->
      "\\cSetTy {" ++ typeToLatex alpha ++ "}"
    _ ->
      case C.setElementTypeResult ty of
        Just alpha -> "\\cSetTy {" ++ typeToLatex alpha ++ "}"
        Nothing -> typeToLatex ty

opToLatex :: C.Expr -> String
opToLatex op =
  case op of
    C.Con name _ ->
      symbolToLatex name
    C.SubseteqPC _ ->
      "\\subseteq"
    C.UnionPC _ ->
      "\\cup"
    C.IntersPC _ ->
      "\\cap"
    C.SetDiffPC _ ->
      "\\setminus"
    C.SubfuneqPC _ _ ->
      "\\sqsubseteq"
    C.FunCompPC _ _ _ ->
      "\\circ"
    C.RestrictPC _ _ ->
      "|"
    C.AppendPC _ ->
      "++"
    _ ->
      compactToLatex op

symbolToLatex :: String -> String
symbolToLatex = conNameLatex

typedName :: String -> C.Type -> String
typedName name ty =
  "\\mName{" ++ name ++ "}_{" ++ typeToLatex ty ++ "}"
