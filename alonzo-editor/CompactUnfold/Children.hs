module CompactUnfold.Children where

import qualified CompactNotation as C

isPrimitiveCompact :: C.Expr -> Bool
isPrimitiveCompact c =
  case c of
    C.Var _ _ -> True
    C.Con _ _ -> True
    C.Eq e1 e2 -> isPrimitiveCompact e1 && isPrimitiveCompact e2
    C.FunApp f e -> isPrimitiveCompact f && isPrimitiveCompact e
    C.FunAbs v e -> isPrimitiveCompact v && isPrimitiveCompact e
    C.DefDes v e -> isPrimitiveCompact v && isPrimitiveCompact e
    C.OrdPair e1 e2 -> isPrimitiveCompact e1 && isPrimitiveCompact e2
    _ -> False

isCoreCompactHead :: C.Expr -> Bool
isCoreCompactHead c =
  case c of
    C.Var _ _ -> True
    C.Con _ _ -> True
    C.Eq _ _ -> True
    C.FunApp _ _ -> True
    C.FunAbs _ _ -> True
    C.DefDes _ _ -> True
    C.OrdPair _ _ -> True
    _ -> False

children :: C.Expr -> [C.Expr]
children c =
  case c of
    C.AliasRef _ -> []
    C.Var _ _ -> []
    C.Con _ _ -> []
    C.Eq e1 e2 -> [e1, e2]
    C.FunApp f e -> [f, e]
    C.FunAbs v e -> [v, e]
    C.DefDes v e -> [v, e]
    C.OrdPair e1 e2 -> [e1, e2]
    C.TruePC -> []
    C.FalsePC -> []
    C.AndPC -> []
    C.And e1 e2 -> [e1, e2]
    C.ImplPC -> []
    C.Impl e1 e2 -> [e1, e2]
    C.NegPC -> []
    C.Neg e -> [e]
    C.OrPC -> []
    C.Or e1 e2 -> [e1, e2]
    C.Bin e1 op e2 -> [e1, op, e2]
    C.Iff e1 e2 -> [e1, e2]
    C.NEq e1 e2 -> [e1, e2]
    C.LE e1 e2 -> [e1, e2]
    C.GE e1 e2 -> [e1, e2]
    C.LT e1 e2 -> [e1, e2]
    C.GT e1 e2 -> [e1, e2]
    C.Eq2 e1 e2 e3 -> [e1, e2, e3]
    C.Bin2 e1 op1 e2 op2 e3 -> [e1, op1, e2, op2, e3]
    C.Forall v e -> [v, e]
    C.Forsome v e -> [v, e]
    C.ForsomeU v e -> [v, e]
    C.BotPC _ -> []
    C.EmpFunPC _ _ -> []
    C.IsDef e -> [e]
    C.IsUndef e -> [e]
    C.QEq e1 e2 -> [e1, e2]
    C.NQEq e1 e2 -> [e1, e2]
    C.If cnd e1 e2 -> [cnd, e1, e2]
    C.In e set -> [e, set]
    C.NIn e set -> [e, set]
    C.Set v e -> [v, e]
    C.EmpSetPC _ -> []
    C.EmpSetAltPC _ -> []
    C.UnivSetPC _ -> []
    C.FinSetPC _ _ -> []
    C.FinSet es -> es
    C.SubseteqPC _ -> []
    C.SubsetLE e1 e2 -> [e1, e2]
    C.SubsetGE e1 e2 -> [e1, e2]
    C.SubsetLT e1 e2 -> [e1, e2]
    C.SubsetGT e1 e2 -> [e1, e2]
    C.UnionPC _ -> []
    C.IntersPC _ -> []
    C.ComplPC _ -> []
    C.Compl e -> [e]
    C.SetDiffPC _ -> []
    C.Tuple es -> es
    C.FstPC _ _ -> []
    C.SndPC _ _ -> []
    C.IdFunPC _ -> []
    C.DomPC _ _ -> []
    C.RanPC _ _ -> []
    C.SubfuneqPC _ _ -> []
    C.SubfunLE f g -> [f, g]
    C.SubfunGE f g -> [f, g]
    C.SubfunLT f g -> [f, g]
    C.SubfunGT f g -> [f, g]
    C.FunCompPC _ _ _ -> []
    C.FunComp f g -> [f, g]
    C.RestrictPC _ _ -> []
    C.Restrict f set -> [f, set]
    C.TOTAL f -> [f]
    C.TOTAL2 f -> [f]
    C.SURJ f -> [f]
    C.SURJ2 f -> [f]
    C.INJ f -> [f]
    C.INJ2 f -> [f]
    C.BIJ f -> [f]
    C.DISTINCT es -> es
    C.FunAbsQTy v q e -> [v, q, e]
    C.ForallQTy v q e -> [v, q, e]
    C.ForsomeQTy v q e -> [v, q, e]
    C.DefDesQTy v q e -> [v, q, e]
    C.IsDefInQTy e q -> [e, q]
    C.IsUndefInQTy e q -> [e, q]
    C.FunQTyPC _ _ -> []
    C.ProdQTyPC _ _ -> []
    C.SetQTy q -> [q]
    C.FunQTyQQ q r -> [q, r]
    C.FunQTyTQ _ r -> [r]
    C.FunQTyQT q _ -> [q]
    C.ProdQTyQQ q r -> [q, r]
    C.ProdQTyTQ _ r -> [r]
    C.ProdQTyQT q _ -> [q]
    C.TOTAL_ON f q r -> [f, q, r]
    C.TOTAL_ON2 f q r s -> [f, q, r, s]
    C.SURJ_ON f q r -> [f, q, r]
    C.SURJ_ON2 f q r s -> [f, q, r, s]
    C.INJ_ON f q -> [f, q]
    C.INJ_ON2 f q r -> [f, q, r]
    C.BIJ_ON f q r -> [f, q, r]
    C.INF q -> [q]
    C.FIN q -> [q]
    C.COUNT q -> [q]
    C.PiPC _ _ -> []
    C.Pi v q r -> [v, q, r]
    C.SigmaPC _ _ -> []
    C.Sigma v q r -> [v, q, r]
    C.SequencesPC _ -> []
    C.SeqQTy _ -> []
    C.StreamsPC _ -> []
    C.SeqInfQTy _ -> []
    C.ListsPC _ -> []
    C.SeqFinQTy _ -> []
    C.ConsPC _ -> []
    C.Cons e s -> [e, s]
    C.HeadPC _ -> []
    C.TailPC _ -> []
    C.NilPC _ -> []
    C.List es -> es
    C.LenPC _ -> []
    C.Len e -> [e]
    C.AppendPC _ -> []
    C.NlistsPC _ -> []
    C.SeqNFinQTy _ n -> [n]
    C.Minus e -> [e]
    C.Recip e -> [e]
    C.Frac a b -> [a, b]
    C.Abs e -> [e]
    C.Sqrt e -> [e]
    C.Norm e -> [e]
    C.Sum v lower upper body -> [v, lower, upper, body]
    C.Prod v lower upper body -> [v, lower, upper, body]
    C.Lim v at body -> [v, at, body]
    C.RightLim v at body -> [v, at, body]
    C.LeftLim v at body -> [v, at, body]
    C.LimSeq v body -> [v, body]
    C.Integral lower upper body v -> [lower, upper, body, v]
    C.SetOpPC _ _ _ -> []
    C.FunCompPairPC _ _ _ -> []
    C.FunCompPair f g -> [f, g]
    C.FunAppPairPC _ _ -> []
    C.MONOID carrier operation identity -> [carrier, operation, identity]
    C.COM_MONOID carrier operation identity -> [carrier, operation, identity]
    C.MON_ACTION monoidCarrier actedCarrier monoidOperation identity action ->
      [monoidCarrier, actedCarrier, monoidOperation, identity, action]
    C.MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism ->
      [sourceCarrier, targetCarrier, sourceOperation, sourceIdentity, targetOperation, targetIdentity, homomorphism]
    C.CatApp left right -> [left, right]
    C.SetCatApp left right -> [left, right]
    C.IterCat variable lower upper body -> [variable, lower, upper, body]

compactKind :: C.Expr -> String
compactKind c =
  head (words (show c))
