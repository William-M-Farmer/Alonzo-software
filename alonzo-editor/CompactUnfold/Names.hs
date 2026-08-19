module CompactUnfold.Names where

import qualified CompactNotation as C

allVarNames :: C.Expr -> [String]
allVarNames expr =
  case expr of
    C.AliasRef _ -> []
    C.Var name _ -> [name]
    C.Con _ _ -> []
    C.Eq e1 e2 -> both e1 e2
    C.FunApp f e -> both f e
    C.FunAbs v e -> both v e
    C.DefDes v e -> both v e
    C.OrdPair e1 e2 -> both e1 e2
    C.TruePC -> []
    C.FalsePC -> []
    C.AndPC -> []
    C.And e1 e2 -> both e1 e2
    C.ImplPC -> []
    C.Impl e1 e2 -> both e1 e2
    C.NegPC -> []
    C.Neg e -> allVarNames e
    C.OrPC -> []
    C.Or e1 e2 -> both e1 e2
    C.Bin e1 op e2 -> allVarNames e1 ++ allVarNames op ++ allVarNames e2
    C.Iff e1 e2 -> both e1 e2
    C.NEq e1 e2 -> both e1 e2
    C.LE e1 e2 -> both e1 e2
    C.GE e1 e2 -> both e1 e2
    C.LT e1 e2 -> both e1 e2
    C.GT e1 e2 -> both e1 e2
    C.Eq2 e1 e2 e3 -> allVarNames e1 ++ allVarNames e2 ++ allVarNames e3
    C.Bin2 e1 op1 e2 op2 e3 -> allVarNames e1 ++ allVarNames op1 ++ allVarNames e2 ++ allVarNames op2 ++ allVarNames e3
    C.Forall v e -> both v e
    C.Forsome v e -> both v e
    C.ForsomeU v e -> both v e
    C.BotPC _ -> []
    C.EmpFunPC _ _ -> []
    C.IsDef e -> allVarNames e
    C.IsUndef e -> allVarNames e
    C.QEq e1 e2 -> both e1 e2
    C.NQEq e1 e2 -> both e1 e2
    C.If c e1 e2 -> allVarNames c ++ both e1 e2
    C.In e set -> both e set
    C.NIn e set -> both e set
    C.Set v e -> both v e
    C.EmpSetPC _ -> []
    C.EmpSetAltPC _ -> []
    C.UnivSetPC _ -> []
    C.FinSetPC _ _ -> []
    C.FinSet es -> concatMap allVarNames es
    C.SubseteqPC _ -> []
    C.SubsetLE e1 e2 -> both e1 e2
    C.SubsetGE e1 e2 -> both e1 e2
    C.SubsetLT e1 e2 -> both e1 e2
    C.SubsetGT e1 e2 -> both e1 e2
    C.UnionPC _ -> []
    C.IntersPC _ -> []
    C.ComplPC _ -> []
    C.Compl e -> allVarNames e
    C.SetDiffPC _ -> []
    C.Tuple es -> concatMap allVarNames es
    C.FstPC _ _ -> []
    C.SndPC _ _ -> []
    C.IdFunPC _ -> []
    C.DomPC _ _ -> []
    C.RanPC _ _ -> []
    C.SubfuneqPC _ _ -> []
    C.SubfunLE f g -> both f g
    C.SubfunGE f g -> both f g
    C.SubfunLT f g -> both f g
    C.SubfunGT f g -> both f g
    C.FunCompPC _ _ _ -> []
    C.FunComp f g -> both f g
    C.RestrictPC _ _ -> []
    C.Restrict f set -> both f set
    C.TOTAL f -> allVarNames f
    C.TOTAL2 f -> allVarNames f
    C.SURJ f -> allVarNames f
    C.SURJ2 f -> allVarNames f
    C.INJ f -> allVarNames f
    C.INJ2 f -> allVarNames f
    C.BIJ f -> allVarNames f
    C.DISTINCT es -> concatMap allVarNames es
    C.FunAbsQTy v q e -> allVarNames v ++ allVarNames q ++ allVarNames e
    C.ForallQTy v q e -> allVarNames v ++ allVarNames q ++ allVarNames e
    C.ForsomeQTy v q e -> allVarNames v ++ allVarNames q ++ allVarNames e
    C.DefDesQTy v q e -> allVarNames v ++ allVarNames q ++ allVarNames e
    C.IsDefInQTy e q -> both e q
    C.IsUndefInQTy e q -> both e q
    C.FunQTyPC _ _ -> []
    C.ProdQTyPC _ _ -> []
    C.SetQTy q -> allVarNames q
    C.FunQTyQQ q r -> both q r
    C.FunQTyTQ _ r -> allVarNames r
    C.FunQTyQT q _ -> allVarNames q
    C.ProdQTyQQ q r -> both q r
    C.ProdQTyTQ _ r -> allVarNames r
    C.ProdQTyQT q _ -> allVarNames q
    C.TOTAL_ON f q r -> allVarNames f ++ allVarNames q ++ allVarNames r
    C.TOTAL_ON2 f q r s -> allVarNames f ++ allVarNames q ++ allVarNames r ++ allVarNames s
    C.SURJ_ON f q r -> allVarNames f ++ allVarNames q ++ allVarNames r
    C.SURJ_ON2 f q r s -> allVarNames f ++ allVarNames q ++ allVarNames r ++ allVarNames s
    C.INJ_ON f q -> both f q
    C.INJ_ON2 f q r -> allVarNames f ++ allVarNames q ++ allVarNames r
    C.BIJ_ON f q r -> allVarNames f ++ allVarNames q ++ allVarNames r
    C.INF q -> allVarNames q
    C.FIN q -> allVarNames q
    C.COUNT q -> allVarNames q
    C.PiPC _ _ -> []
    C.Pi v q r -> allVarNames v ++ allVarNames q ++ allVarNames r
    C.SigmaPC _ _ -> []
    C.Sigma v q r -> allVarNames v ++ allVarNames q ++ allVarNames r
    C.SequencesPC _ -> []
    C.SeqQTy _ -> []
    C.StreamsPC _ -> []
    C.SeqInfQTy _ -> []
    C.ListsPC _ -> []
    C.SeqFinQTy _ -> []
    C.ConsPC _ -> []
    C.Cons e s -> both e s
    C.HeadPC _ -> []
    C.TailPC _ -> []
    C.NilPC _ -> []
    C.List es -> concatMap allVarNames es
    C.LenPC _ -> []
    C.Len e -> allVarNames e
    C.AppendPC _ -> []
    C.NlistsPC _ -> []
    C.SeqNFinQTy _ n -> allVarNames n
    C.Minus e -> allVarNames e
    C.Recip e -> allVarNames e
    C.Frac a b -> both a b
    C.Abs e -> allVarNames e
    C.Sqrt e -> allVarNames e
    C.Norm e -> allVarNames e
    C.Sum v lower upper body -> allVarNames v ++ allVarNames lower ++ allVarNames upper ++ allVarNames body
    C.Prod v lower upper body -> allVarNames v ++ allVarNames lower ++ allVarNames upper ++ allVarNames body
    C.Lim v at body -> allVarNames v ++ allVarNames at ++ allVarNames body
    C.RightLim v at body -> allVarNames v ++ allVarNames at ++ allVarNames body
    C.LeftLim v at body -> allVarNames v ++ allVarNames at ++ allVarNames body
    C.LimSeq v body -> both v body
    C.Integral lower upper body v -> allVarNames lower ++ allVarNames upper ++ allVarNames body ++ allVarNames v
    C.SetOpPC _ _ _ -> []
    C.FunCompPairPC _ _ _ -> []
    C.FunCompPair f g -> both f g
    C.FunAppPairPC _ _ -> []
    C.MONOID carrier operation identity -> allVarNames carrier ++ allVarNames operation ++ allVarNames identity
    C.COM_MONOID carrier operation identity -> allVarNames carrier ++ allVarNames operation ++ allVarNames identity
    C.MON_ACTION monoidCarrier actedCarrier monoidOperation identity action ->
      allVarNames monoidCarrier
        ++ allVarNames actedCarrier
        ++ allVarNames monoidOperation
        ++ allVarNames identity
        ++ allVarNames action
    C.MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism ->
      allVarNames sourceCarrier
        ++ allVarNames targetCarrier
        ++ allVarNames sourceOperation
        ++ allVarNames sourceIdentity
        ++ allVarNames targetOperation
        ++ allVarNames targetIdentity
        ++ allVarNames homomorphism
    C.CatApp left right -> both left right
    C.SetCatApp left right -> both left right
    C.IterCat variable lower upper body ->
      allVarNames variable ++ allVarNames lower ++ allVarNames upper ++ allVarNames body
  where
    both a b = allVarNames a ++ allVarNames b
