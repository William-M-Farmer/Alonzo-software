{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Eta reduce" #-}
{-# HLINT ignore "Use tuple-section" #-}
{-# HLINT ignore "Use record patterns" #-}
module CompactUnfold
  ( isCoreCompactHead,
    UsedNames,
    preparedUnfoldUsedNames,
    unfoldPreparedHead,
    protectPreparedBinder,
    oneStepExceedsLimit,
  )
where

import CompactUnfold.Children
import CompactUnfold.Names
import Data.List (nub)
import qualified CompactNotation as C

type UsedNames = [String]

oneStepNodeLimit :: Integer
oneStepNodeLimit = 25000

oneStepExceedsLimit :: C.Expr -> Bool
oneStepExceedsLimit expr = estimatedNodes expr > oneStepNodeLimit
  where
    estimatedNodes compact =
      case compact of
        C.DISTINCT expressions ->
          let count = toInteger (length expressions)
              pairCount = count * (count - 1) `div` 2
           in 2 * pairCount + 1
        C.FinSetPC size _ -> 3 * toInteger size + 1
        C.FinSet expressions -> 2 * toInteger (length expressions) + 1
        C.Tuple expressions -> toInteger (length expressions)
        C.List expressions -> toInteger (length expressions)
        _ -> 1

preparedUnfoldUsedNames :: C.PreparedAliasEnvironment -> C.Expr -> UsedNames
preparedUnfoldUsedNames environment expr =
  nub (allVarNames expr ++ C.allReachableAliasFreeVariables environment)

unfoldPreparedHead :: C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
unfoldPreparedHead environment checker expr used =
  unfoldWith environment checker expr used

protectPreparedBinder :: C.PreparedAliasEnvironment -> C.Expr -> C.Expr -> UsedNames -> (C.Expr, C.Expr, UsedNames)
protectPreparedBinder environment binder body used =
  case binder of
    C.Var name ty
      | name `elem` C.aliasFreeVariablesIn environment body ->
          let (fresh, used') = freshVar name ty used
           in case fresh of
                C.Var freshName _ -> (fresh, renameBound name ty freshName body, used')
                _ -> (binder, body, used)
    _ -> (binder, body, used)

unfoldWith :: C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
unfoldWith environment checker c used =
  case c of
    C.AliasRef name ->
      case C.lookupPreparedAlias name environment of
        Nothing -> error ("Unresolved alias reference: " ++ name)
        Just body -> expand body used
    C.Var _ _ ->
      (c, used)
    C.Con _ _ ->
      (c, used)
    C.Eq _ _ -> (c, used)
    C.FunApp _ _ -> (c, used)
    C.FunAbs _ _ -> (c, used)
    C.DefDes _ _ -> (c, used)
    C.OrdPair _ _ -> (c, used)

    C.TruePC ->
      let (x, used1) = freshVar "x" C.BoolTy used
       in expand (C.Eq (C.FunAbs x x) (C.FunAbs x x)) used1
    C.FalsePC ->
      let (x, used1) = freshVar "x" C.BoolTy used
       in expand (C.Eq (C.FunAbs x C.TruePC) (C.FunAbs x x)) used1
    C.AndPC ->
      let (x, used1) = freshVar "x" C.BoolTy used
          (y, used2) = freshVar "y" C.BoolTy used1
          gTy = C.FunTy C.BoolTy (C.FunTy C.BoolTy C.BoolTy)
          (g, used3) = freshVar "g" gTy used2
          lhs = C.FunAbs g (app2 g C.TruePC C.TruePC)
          rhs = C.FunAbs g (app2 g x y)
       in expand (C.FunAbs x (C.FunAbs y (C.Eq lhs rhs))) used3
    C.And e1 e2 ->
      expand (app2 C.AndPC e1 e2) used
    C.ImplPC ->
      let (x, used1) = freshVar "x" C.BoolTy used
          (y, used2) = freshVar "y" C.BoolTy used1
       in expand (C.FunAbs x (C.FunAbs y (C.Eq x (C.And x y)))) used2
    C.Impl e1 e2 ->
      expand (app2 C.ImplPC e1 e2) used
    C.NegPC ->
      let (x, used1) = freshVar "x" C.BoolTy used
       in expand (C.FunAbs x (C.Eq x C.FalsePC)) used1
    C.Neg e ->
      expand (C.FunApp C.NegPC e) used
    C.OrPC ->
      let (x, used1) = freshVar "x" C.BoolTy used
          (y, used2) = freshVar "y" C.BoolTy used1
       in expand (C.FunAbs x (C.FunAbs y (C.Neg (C.And (C.Neg x) (C.Neg y))))) used2
    C.Or e1 e2 ->
      expand (app2 C.OrPC e1 e2) used

    C.Bin e1 op e2 ->
      let opTy = getTypeA op
       in case C.functionType opTy of
            Just (argumentTy, _) ->
              case C.productType argumentTy of
                Just _ -> expand (C.FunApp op (C.OrdPair e1 e2)) used
                Nothing ->
                  case C.binaryFunctionType opTy of
                    Just _ -> expand (app2 op e1 e2) used
                    Nothing -> error "Bin operator must have binary function type"
            _ ->
              case C.binaryFunctionType opTy of
                Just _ ->
                  expand (app2 op e1 e2) used
                Nothing ->
                  error "Bin operator must have binary function type"
    C.Iff e1 e2 ->
      expand (C.Eq e1 e2) used
    C.NEq e1 e2 ->
      expand (C.Neg (C.Eq e1 e2)) used
    C.LE e1 e2 ->
      let ty = getTypeA e1
       in expand (C.Bin e1 (leConst ty) e2) used
    C.GE e1 e2 ->
      expand (C.LE e2 e1) used
    C.LT e1 e2 ->
      expand (C.And (C.LE e1 e2) (C.NEq e1 e2)) used
    C.GT e1 e2 ->
      expand (C.LT e2 e1) used
    C.Eq2 e1 e2 e3 ->
      expand (C.And (C.Eq e1 e2) (C.Eq e2 e3)) used
    C.Bin2 e1 op1 e2 op2 e3 ->
      expand (C.And (C.Bin e1 op1 e2) (C.Bin e2 op2 e3)) used

    C.Forall v body ->
      expand (C.Eq (C.FunAbs v C.TruePC) (C.FunAbs v body)) used
    C.Forsome v body ->
      expand (C.Neg (C.Forall v (C.Neg body))) used
    C.ForsomeU v body ->
      let ty = varType v
          (y, used1) = freshVar "y" ty used
       in expand (C.Forsome y (C.Eq (C.FunAbs v body) (C.FunAbs v (C.Eq v y)))) used1

    C.BotPC ty ->
      case C.normalizeTupleTypes ty of
        Left msg -> error msg
        Right normalizedTy ->
          if normalizedTy == C.BoolTy
            then expand C.FalsePC used
            else
              let (x, used1) = freshVar "x" normalizedTy used
               in expand (C.DefDes x (C.NEq x x)) used1
    C.EmpFunPC alpha beta ->
      let (x, used1) = freshVar "x" alpha used
       in expand (C.FunAbs x (bottom beta)) used1
    C.IsDef e ->
      expand (C.Eq e e) used
    C.IsUndef e ->
      expand (C.Neg (C.IsDef e)) used
    C.QEq e1 e2 ->
      expand (C.Impl (C.Or (C.IsDef e1) (C.IsDef e2)) (C.Eq e1 e2)) used
    C.NQEq e1 e2 ->
      expand (C.Neg (C.QEq e1 e2)) used
    C.If cond e1 e2 ->
      let ty = getTypeA e1
       in if ty == C.BoolTy
            then expand (boolIf cond e1 e2) used
            else
              let (z, used1) = freshVar "z" ty used
                  body =
                    C.And
                      (C.Impl cond (C.Eq z e1))
                      (C.Impl (C.Neg cond) (C.Eq z e2))
               in expand (C.DefDes z body) used1

    C.In e set ->
      expand (C.FunApp set e) used
    C.NIn e set ->
      expand (C.Neg (C.In e set)) used
    C.Set v body ->
      expand (C.FunAbs v body) used
    C.EmpSetPC ty ->
      let (x, used1) = freshVar "x" ty used
       in expand (C.FunAbs x C.FalsePC) used1
    C.EmpSetAltPC ty ->
      expand (C.EmpSetPC ty) used
    C.UnivSetPC ty ->
      let (x, used1) = freshVar "x" ty used
       in expand (C.FunAbs x C.TruePC) used1
    C.FinSetPC n ty ->
      finiteSetUnfold aliases recursive n ty used
    C.FinSet es ->
      case es of
        [] -> error "FinSet expects at least one expression"
        e : _ ->
          expand (applyAll (C.FinSetPC (length es) (getTypeA e)) es) used
    C.SubseteqPC alpha ->
      let setTy = C.setTy alpha
          (a, used1) = freshVar "a" setTy used
          (b, used2) = freshVar "b" setTy used1
          (x, used3) = freshVar "x" alpha used2
       in expand (C.FunAbs a (C.FunAbs b (C.Forall x (C.Impl (C.In x a) (C.In x b))))) used3
    C.SubsetLE e1 e2 ->
      let alpha = setElementType (getTypeA e1)
       in expand (C.Bin e1 (C.SubseteqPC alpha) e2) used
    C.SubsetGE e1 e2 ->
      expand (C.SubsetLE e2 e1) used
    C.SubsetLT e1 e2 ->
      expand (C.And (C.SubsetLE e1 e2) (C.NEq e1 e2)) used
    C.SubsetGT e1 e2 ->
      expand (C.SubsetLT e2 e1) used
    C.UnionPC alpha ->
      setBinary aliases recursive alpha C.Or used
    C.IntersPC alpha ->
      setBinary aliases recursive alpha C.And used
    C.ComplPC alpha ->
      let setTy = C.setTy alpha
          (a, used1) = freshVar "a" setTy used
          (x, used2) = freshVar "x" alpha used1
       in expand (C.FunAbs a (C.Set x (C.NIn x a))) used2
    C.Compl e ->
      let alpha = setElementType (getTypeA e)
       in expand (C.FunApp (C.ComplPC alpha) e) used
    C.SetDiffPC alpha ->
      let setTy = C.setTy alpha
          (a, used1) = freshVar "a" setTy used
          (b, used2) = freshVar "b" setTy used1
       in expand (C.FunAbs a (C.FunAbs b (C.Bin a (C.IntersPC alpha) (C.Compl b)))) used2
    C.Tuple es ->
      case es of
        [] -> error "Tuple expects at least one expression"
        [e] -> expand e used
        e : rest -> expand (C.OrdPair e (C.Tuple rest)) used
    C.FstPC alpha beta ->
      let pairTy = C.ProdTy alpha beta
          (p, used1) = freshVar "p" pairTy used
       in if alpha == C.BoolTy
            then
              let (y, used2) = freshVar "y" beta used1
               in expand (C.FunAbs p (C.Forsome y (C.Eq p (C.OrdPair C.TruePC y)))) used2
            else
              let (x, used2) = freshVar "x" alpha used1
                  (y, used3) = freshVar "y" beta used2
               in expand (C.FunAbs p (C.DefDes x (C.Forsome y (C.Eq p (C.OrdPair x y))))) used3
    C.SndPC alpha beta ->
      let pairTy = C.ProdTy alpha beta
          (p, used1) = freshVar "p" pairTy used
       in if beta == C.BoolTy
            then
              let (x, used2) = freshVar "x" alpha used1
               in expand (C.FunAbs p (C.Forsome x (C.Eq p (C.OrdPair x C.TruePC)))) used2
            else
              let (y, used2) = freshVar "y" beta used1
                  (x, used3) = freshVar "x" alpha used2
               in expand (C.FunAbs p (C.DefDes y (C.Forsome x (C.Eq p (C.OrdPair x y))))) used3

    C.IdFunPC ty ->
      let (x, used1) = freshVar "x" ty used
       in expand (C.FunAbs x x) used1
    C.DomPC alpha beta ->
      let funTy = C.FunTy alpha beta
          (f, used1) = freshVar "f" funTy used
          (x, used2) = freshVar "x" alpha used1
       in expand (C.FunAbs f (C.Set x (C.IsDef (C.FunApp f x)))) used2
    C.RanPC alpha beta ->
      let funTy = C.FunTy alpha beta
          (f, used1) = freshVar "f" funTy used
          (y, used2) = freshVar "y" beta used1
          (x, used3) = freshVar "x" alpha used2
       in expand (C.FunAbs f (C.Set y (C.Forsome x (C.Eq (C.FunApp f x) y)))) used3
    C.SubfuneqPC alpha beta ->
      let funTy = C.FunTy alpha beta
          (f, used1) = freshVar "f" funTy used
          (g, used2) = freshVar "g" funTy used1
          (x, used3) = freshVar "x" alpha used2
          premise = C.In x (C.FunApp (C.DomPC alpha beta) f)
          conclusion = C.Eq (C.FunApp f x) (C.FunApp g x)
       in expand (C.FunAbs f (C.FunAbs g (C.Forall x (C.Impl premise conclusion)))) used3
    C.SubfunLE f g ->
      case C.functionType (getTypeA f) of
        Just (alpha, beta) ->
          expand (C.Bin f (C.SubfuneqPC alpha beta) g) used
        Nothing -> error "SubfunLE expects function expressions"
    C.SubfunGE f g ->
      expand (C.SubfunLE g f) used
    C.SubfunLT f g ->
      expand (C.And (C.SubfunLE f g) (C.NEq f g)) used
    C.SubfunGT f g ->
      expand (C.SubfunLT g f) used
    C.FunCompPC alpha beta gamma ->
      let (f, used1) = freshVar "f" (C.FunTy alpha beta) used
          (g, used2) = freshVar "g" (C.FunTy beta gamma) used1
          (x, used3) = freshVar "x" alpha used2
       in expand (C.FunAbs f (C.FunAbs g (C.FunAbs x (C.FunApp g (C.FunApp f x))))) used3
    C.FunComp f g ->
      case (C.functionType (getTypeA f), C.functionType (getTypeA g)) of
        (Just (alpha, beta), Just (beta', gamma))
          | beta == beta' -> expand (app2 (C.FunCompPC alpha beta gamma) f g) used
        _ -> error "FunComp expects composable function expressions"
    C.RestrictPC alpha beta ->
      let funTy = C.FunTy alpha beta
          (f, used1) = freshVar "f" funTy used
          (s, used2) = freshVar "s" (C.setTy alpha) used1
          (x, used3) = freshVar "x" alpha used2
       in expand (C.FunAbs f (C.FunAbs s (C.FunAbs x (C.If (C.In x s) (C.FunApp f x) (bottom beta))))) used3
    C.Restrict f set ->
      case C.functionType (getTypeA f) of
        Just (alpha, beta) ->
          expand (app2 (C.RestrictPC alpha beta) f set) used
        Nothing -> error "Restrict expects a function expression"

    C.TOTAL f ->
      case C.functionType (getTypeA f) of
        Just (alpha, _) ->
          let (x, used1) = freshVar "x" alpha used
           in expand (C.Forall x (C.IsDef (C.FunApp f x))) used1
        Nothing -> error "TOTAL expects a function"
    C.TOTAL2 f ->
      case C.binaryFunctionType (getTypeA f) of
        Just (alpha, beta, _) ->
          let (x, used1) = freshVar "x" alpha used
              (y, used2) = freshVar "y" beta used1
           in expand (C.Forall x (C.Forall y (C.IsDef (app2 f x y)))) used2
        Nothing -> error "TOTAL2 expects a binary curried function"
    C.SURJ f ->
      case C.functionType (getTypeA f) of
        Just (alpha, beta) ->
          let (y, used1) = freshVar "y" beta used
              (x, used2) = freshVar "x" alpha used1
           in expand (C.Forall y (C.Forsome x (C.Eq (C.FunApp f x) y))) used2
        Nothing -> error "SURJ expects a function"
    C.SURJ2 f ->
      case C.binaryFunctionType (getTypeA f) of
        Just (alpha, beta, gamma) ->
          let (z, used1) = freshVar "z" gamma used
              (x, used2) = freshVar "x" alpha used1
              (y, used3) = freshVar "y" beta used2
           in expand (C.Forall z (C.Forsome x (C.Forsome y (C.Eq (app2 f x y) z)))) used3
        Nothing -> error "SURJ2 expects a binary curried function"
    C.INJ f ->
      case C.functionType (getTypeA f) of
        Just (alpha, _) ->
          let (x, used1) = freshVar "x" alpha used
              (x', used2) = freshVar "x'" alpha used1
              body = C.Impl (C.Eq (C.FunApp f x) (C.FunApp f x')) (C.Eq x x')
           in expand (C.Forall x (C.Forall x' body)) used2
        Nothing -> error "INJ expects a function"
    C.INJ2 f ->
      case C.binaryFunctionType (getTypeA f) of
        Just (alpha, beta, _) ->
          let (x, used1) = freshVar "x" alpha used
              (x', used2) = freshVar "x'" alpha used1
              (y, used3) = freshVar "y" beta used2
              (y', used4) = freshVar "y'" beta used3
              body =
                C.Impl
                  (C.Eq (app2 f x y) (app2 f x' y'))
                  (C.And (C.Eq x x') (C.Eq y y'))
           in expand (C.Forall x (C.Forall x' (C.Forall y (C.Forall y' body)))) used4
        Nothing -> error "INJ2 expects a binary curried function"
    C.BIJ f ->
      expand (C.And (C.TOTAL f) (C.And (C.SURJ f) (C.INJ f))) used
    C.DISTINCT es ->
      case es of
        [] -> error "DISTINCT expects at least two expressions"
        [_] -> error "DISTINCT expects at least two expressions"
        _ -> expand (foldAnd [C.NEq a b | (a, b) <- pairs es]) used

    -- Table 6.9 (Simple Type Theory)
    C.FunAbsQTy v q body ->
      expand (C.FunAbs v (C.If (C.In v q) body (bottom (getTypeA body)))) used
    C.ForallQTy v q body ->
      expand (C.Forall v (C.Impl (C.In v q) body)) used
    C.ForsomeQTy v q body ->
      expand (C.Forsome v (C.And (C.In v q) body)) used
    C.DefDesQTy v q body ->
      expand (C.DefDes v (C.And (C.In v q) body)) used
    C.IsDefInQTy e q ->
      expand (C.And (C.IsDef e) (C.In e q)) used
    C.IsUndefInQTy e q ->
      expand (C.Neg (C.IsDefInQTy e q)) used
    C.FunQTyPC alpha beta ->
      let (s, used1) = freshVar "s" (C.setTy alpha) used
          (t, used2) = freshVar "t" (C.setTy beta) used1
          (f, used3) = freshVar "f" (C.FunTy alpha beta) used2
          (x, used4) = freshVar "x" alpha used3
          fx = C.FunApp f x
          body = C.Forall x (C.Impl (C.IsDef fx) (C.And (C.In x s) (C.In fx t)))
       in expand (C.FunAbs s (C.FunAbs t (C.Set f body))) used4
    C.ProdQTyPC alpha beta ->
      let (s, used1) = freshVar "s" (C.setTy alpha) used
          (t, used2) = freshVar "t" (C.setTy beta) used1
          (p, used3) = freshVar "p" (C.ProdTy alpha beta) used2
          fstP = C.FunApp (C.FstPC alpha beta) p
          sndP = C.FunApp (C.SndPC alpha beta) p
       in expand (C.FunAbs s (C.FunAbs t (C.Set p (C.And (C.In fstP s) (C.In sndP t))))) used3
    C.SetQTy q ->
      let alpha = setElementType (getTypeA q)
          setAlpha = C.setTy alpha
          (s, used1) = freshVar "s" setAlpha used
       in expand (C.Set s (C.SubsetLE s q)) used1
    C.FunQTyQQ q r ->
      let alpha = setElementType (getTypeA q)
          beta = setElementType (getTypeA r)
       in if beta == C.BoolTy
            then expand (C.SetQTy q) used
            else expand (app2 (C.FunQTyPC alpha beta) q r) used
    C.FunQTyTQ alpha r ->
      expand (C.FunQTyQQ (C.UnivSetPC alpha) r) used
    C.FunQTyQT q beta ->
      if beta == C.BoolTy
        then expand (C.SetQTy q) used
        else expand (C.FunQTyQQ q (C.UnivSetPC beta)) used
    C.ProdQTyQQ q r ->
      let alpha = setElementType (getTypeA q)
          beta = setElementType (getTypeA r)
       in expand (app2 (C.ProdQTyPC alpha beta) q r) used
    C.ProdQTyTQ alpha r ->
      expand (C.ProdQTyQQ (C.UnivSetPC alpha) r) used
    C.ProdQTyQT q beta ->
      expand (C.ProdQTyQQ q (C.UnivSetPC beta)) used
    C.TOTAL_ON f q r ->
      case C.functionType (getTypeA f) of
        Just (alpha, _) ->
          let (x, used1) = freshVar "x" alpha used
           in expand (C.ForallQTy x q (C.IsDefInQTy (C.FunApp f x) r)) used1
        Nothing -> error "TOTAL_ON expects a function"
    C.TOTAL_ON2 f q r s ->
      case C.binaryFunctionType (getTypeA f) of
        Just (alpha, beta, _) ->
          let (x, used1) = freshVar "x" alpha used
              (y, used2) = freshVar "y" beta used1
           in expand (C.ForallQTy x q (C.ForallQTy y r (C.IsDefInQTy (app2 f x y) s))) used2
        Nothing -> error "TOTAL_ON2 expects a binary curried function"
    C.SURJ_ON f q r ->
      case C.functionType (getTypeA f) of
        Just (alpha, beta) ->
          let (y, used1) = freshVar "y" beta used
              (x, used2) = freshVar "x" alpha used1
           in expand (C.ForallQTy y r (C.ForsomeQTy x q (C.Eq (C.FunApp f x) y))) used2
        Nothing -> error "SURJ_ON expects a function"
    C.SURJ_ON2 f q r s ->
      case C.binaryFunctionType (getTypeA f) of
        Just (alpha, beta, gamma) ->
          let (z, used1) = freshVar "z" gamma used
              (x, used2) = freshVar "x" alpha used1
              (y, used3) = freshVar "y" beta used2
           in expand (C.ForallQTy z s (C.ForsomeQTy x q (C.ForsomeQTy y r (C.Eq (app2 f x y) z)))) used3
        Nothing -> error "SURJ_ON2 expects a binary curried function"
    C.INJ_ON f q ->
      case C.functionType (getTypeA f) of
        Just (alpha, _) ->
          let (x, used1) = freshVar "x" alpha used
              (x', used2) = freshVar "x'" alpha used1
              body = C.Impl (C.Eq (C.FunApp f x) (C.FunApp f x')) (C.Eq x x')
           in expand (C.ForallQTy x q (C.ForallQTy x' q body)) used2
        Nothing -> error "INJ_ON expects a function"
    C.INJ_ON2 f q r ->
      case C.binaryFunctionType (getTypeA f) of
        Just (alpha, beta, _) ->
          let (x, used1) = freshVar "x" alpha used
              (x', used2) = freshVar "x'" alpha used1
              (y, used3) = freshVar "y" beta used2
              (y', used4) = freshVar "y'" beta used3
              body =
                C.Impl
                  (C.Eq (app2 f x y) (app2 f x' y'))
                  (C.And (C.Eq x x') (C.Eq y y'))
           in expand (C.ForallQTy x q (C.ForallQTy x' q (C.ForallQTy y r (C.ForallQTy y' r body)))) used4
        Nothing -> error "INJ_ON2 expects a binary curried function"
    C.BIJ_ON f q r ->
      expand (C.And (C.TOTAL_ON f q r) (C.And (C.SURJ_ON f q r) (C.INJ_ON f q))) used
    C.INF q ->
      let alpha = setElementType (getTypeA q)
          qTy = C.setTy alpha
          (s, used1) = freshVar "s" qTy used
          (f, used2) = freshVar "f" (C.FunTy alpha alpha) used1
          strictSubset = C.SubsetLT s q
       in expand (C.Forsome s (C.And strictSubset (C.Forsome f (C.BIJ_ON f s q)))) used2
    C.FIN q ->
      expand (C.Neg (C.INF q)) used
    C.COUNT q ->
      let alpha = setElementType (getTypeA q)
          qTy = C.setTy alpha
          (s, used1) = freshVar "s" qTy used
          (f, used2) = freshVar "f" (C.FunTy alpha alpha) used1
          infiniteSubset = C.And (C.SubsetLE s q) (C.INF s)
       in expand (C.Forall s (C.Impl infiniteSubset (C.Forsome f (C.BIJ_ON f s q)))) used2

    -- Table 6.10 (Simple Type Theory)
    C.PiPC alpha beta ->
      piPCUnfold aliases recursive alpha beta used
    C.Pi v q r ->
      let alpha = varType v
          beta = setElementType (getTypeA r)
       in expand (app2 (C.PiPC alpha beta) q (C.FunAbs v r)) used
    C.SigmaPC alpha beta ->
      sigmaPCUnfold aliases recursive alpha beta used
    C.Sigma v q r ->
      let alpha = varType v
          beta = setElementType (getTypeA r)
       in expand (app2 (C.SigmaPC alpha beta) q (C.FunAbs v r)) used

    -- Table 11.1 (Simple Type Theory)
    C.SequencesPC beta ->
      expand (C.FunQTyQT naturalNumbers beta) used
    C.SeqQTy beta ->
      expand (C.SequencesPC beta) used
    C.StreamsPC beta ->
      streamsPCUnfold aliases recursive sequenceIndexType beta used
    C.SeqInfQTy beta ->
      expand (C.StreamsPC beta) used
    C.ListsPC beta ->
      listsPCUnfold aliases recursive sequenceIndexType beta used
    C.SeqFinQTy beta ->
      expand (C.ListsPC beta) used
    C.ConsPC beta ->
      consPCUnfold aliases recursive sequenceIndexType beta used
    C.Cons headExpr tailExpr ->
      case C.functionType (getTypeA tailExpr) of
        Just (_, beta) -> expand (app2 (C.ConsPC beta) headExpr tailExpr) used
        Nothing -> error "Cons expects its tail to be a sequence"
    C.HeadPC beta ->
      headPCUnfold aliases recursive sequenceIndexType beta used
    C.TailPC beta ->
      tailPCUnfold aliases recursive sequenceIndexType beta used
    C.NilPC beta ->
      expand (C.EmpFunPC sequenceIndexType beta) used
    C.List elements ->
      case elements of
        [] -> error "List expects at least one element"
        element : _ ->
          let beta = getTypeA element
           in expand (foldr C.Cons (C.NilPC beta) elements) used
    C.LenPC beta ->
      lenPCUnfold aliases recursive sequenceIndexType beta used
    C.Len sequence ->
      case C.functionType (getTypeA sequence) of
        Just (_, beta) -> expand (C.FunApp (C.LenPC beta) sequence) used
        Nothing -> error "Len expects a sequence"
    C.AppendPC beta ->
      appendPCUnfold aliases recursive sequenceIndexType beta used
    C.NlistsPC beta ->
      nlistsPCUnfold aliases recursive sequenceIndexType beta used
    C.SeqNFinQTy beta lengthExpr ->
      expand (C.FunApp (C.NlistsPC beta) lengthExpr) used

    -- Table 13.1 (Simple Type Theory)
    C.Minus expr ->
      expand (C.FunApp (C.Con "neg" (C.FunTy realType realType)) expr) used
    C.Recip expr ->
      expand (C.FunApp (C.Con "recip" (C.FunTy realType realType)) expr) used
    C.Frac numerator denominator ->
      expand (app2 (C.Con "/" (binaryRealType realType)) numerator denominator) used
    C.Abs expr ->
      expand (C.FunApp (C.Con "abs" (C.FunTy realType realType)) expr) used
    C.Sqrt expr ->
      expand (C.FunApp (C.Con "sqrt" (C.FunTy realType realType)) expr) used
    C.Norm expr ->
      let normType = C.FunTy (C.FunTy realType realType) realType
       in expand (C.FunApp (C.Con "norm" normType) expr) used
    C.Sum variable lower upper body ->
      let (variable', body', used1) = protectPreparedBinder environment variable body used
          sumType = C.FunTy realType (C.FunTy realType (C.FunTy (C.FunTy realType realType) realType))
       in expand (app3 (C.Con "sum" sumType) lower upper (C.FunAbs variable' body')) used1
    C.Prod variable lower upper body ->
      let (variable', body', used1) = protectPreparedBinder environment variable body used
          prodType = C.FunTy realType (C.FunTy realType (C.FunTy (C.FunTy realType realType) realType))
       in expand (app3 (C.Con "prod" prodType) lower upper (C.FunAbs variable' body')) used1
    C.Lim variable at body ->
      realLimitUnfold "lim" environment recursive variable at body used
    C.RightLim variable at body ->
      realLimitUnfold "right-lim" environment recursive variable at body used
    C.LeftLim variable at body ->
      realLimitUnfold "left-lim" environment recursive variable at body used
    C.LimSeq variable body ->
      let (variable', body', used1) = protectPreparedBinder environment variable body used
          limSeqType = C.FunTy (C.FunTy realType realType) realType
       in expand (C.FunApp (C.Con "lim-seq" limSeqType) (C.FunAbsQTy variable' naturalNumbers body')) used1
    C.Integral lower upper body variable ->
      let (variable', body', used1) = protectPreparedBinder environment variable body used
          integralType = C.FunTy (C.FunTy realType realType) (C.FunTy realType (C.FunTy realType realType))
       in expand (app3 (C.Con "integral" integralType) (C.FunAbs variable' body') lower upper) used1

    -- Table 9 (Monoid Theory in Alonzo)
    C.SetOpPC alpha beta gamma ->
      setOpPCUnfold aliases recursive alpha beta gamma used
    C.FunCompPairPC alpha beta gamma ->
      funCompPairPCUnfold aliases recursive alpha beta gamma used
    C.FunCompPair f g ->
      case (C.functionType (getTypeA f), C.functionType (getTypeA g)) of
        (Just (alpha, beta), Just (beta', gamma))
          | beta == beta' ->
              expand (C.FunApp (C.FunCompPairPC alpha beta gamma) (C.OrdPair f g)) used
        _ ->
          error "FunCompPair expects composable function expressions"
    C.FunAppPairPC alpha beta ->
      funAppPairPCUnfold aliases recursive alpha beta used

    -- Table 10 (Monoid Theory in Alonzo)
    C.MONOID carrier operation identity ->
      let alpha = setElementType (getTypeA carrier)
       in monoidUnfold aliases recursive alpha carrier operation identity used
    C.COM_MONOID carrier operation identity ->
      let alpha = setElementType (getTypeA carrier)
       in comMonoidUnfold aliases recursive alpha carrier operation identity used
    C.MON_ACTION monoidCarrier actedCarrier monoidOperation identity action ->
      let alpha = setElementType (getTypeA monoidCarrier)
          beta = setElementType (getTypeA actedCarrier)
       in monActionUnfold aliases recursive alpha beta monoidCarrier actedCarrier monoidOperation identity action used
    C.MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism ->
      let alpha = setElementType (getTypeA sourceCarrier)
          beta = setElementType (getTypeA targetCarrier)
       in monHomomUnfold aliases recursive alpha beta sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism used

    -- Table 13 (Monoid Theory in Alonzo)
    C.CatApp left right ->
      let sequenceTy = getTypeA left
          catTy = C.FunTy (C.ProdTy sequenceTy sequenceTy) sequenceTy
       in expand (C.Bin left (C.Con "cat" catTy) right) used
    C.SetCatApp left right ->
      let sequenceSetTy = getTypeA left
          setCatTy = C.FunTy (C.ProdTy sequenceSetTy sequenceSetTy) sequenceSetTy
       in expand (C.Bin left (C.Con "set-cat" setCatTy) right) used
    C.IterCat variable lower upper body ->
      let (variable', body', used1) = protectPreparedBinder environment variable body used
          sequenceTy = getTypeA body'
          iterCatTy =
            C.FunTy
              realType
              (C.FunTy realType (C.FunTy (C.FunTy realType sequenceTy) sequenceTy))
       in expand (app3 (C.Con "iter-cat" iterCatTy) lower upper (C.FunAbs variable' body')) used1
  where
    aliases = C.preparedAliasDefinitions environment
    recursive = False
    expand expr used' = expandResult aliases recursive expr used'
    getTypeA e =
      case C.typeCheckPrepared checker e of
        (_, Left err) -> error (C.typeCheckErrorMessage err)
        (checker', Right typeId) -> C.canonicalTypeValue (C.typeCheckerTypeContext checker') typeId

expandResult :: C.AliasEnvironment -> Bool -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
expandResult _ _ expr used = (expr, used)

setBinary :: C.AliasEnvironment -> Bool -> C.Type -> (C.Expr -> C.Expr -> C.Expr) -> UsedNames -> (C.Expr, UsedNames)
setBinary aliases recursive alpha op used =
  let setTy = C.setTy alpha
      (a, used1) = freshVar "a" setTy used
      (b, used2) = freshVar "b" setTy used1
      (x, used3) = freshVar "x" alpha used2
   in expandResult aliases recursive (C.FunAbs a (C.FunAbs b (C.Set x (op (C.In x a) (C.In x b))))) used3

finiteSetUnfold :: C.AliasEnvironment -> Bool -> Int -> C.Type -> UsedNames -> (C.Expr, UsedNames)
finiteSetUnfold aliases recursive n ty used
  | n < 1 = error "FinSetPC expects a positive size"
  | otherwise =
      let names = ["x_" ++ show i | i <- [1 .. n]] ++ ["x"]
          (vars, used1) = freshVars (map (\name -> (name, ty)) names) used
          elems = take n vars
          x = last vars
          body = foldOr [C.Eq x elemVar | elemVar <- elems]
          expr = foldr C.FunAbs (C.FunAbs x body) elems
       in expandResult aliases recursive expr used1

piPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
piPCUnfold aliases recursive alpha beta used =
  let (s, used1) = freshVar "s" (C.setTy alpha) used
      (t, used2) = freshVar "t" (C.FunTy alpha (C.setTy beta)) used1
      (f, used3) = freshVar "f" (C.FunTy alpha beta) used2
      (x, used4) = freshVar "x" alpha used3
      fx = C.FunApp f x
      body = C.Forall x (C.Impl (C.IsDef fx) (C.And (C.In x s) (C.In fx (C.FunApp t x))))
   in expandResult aliases recursive (C.FunAbs s (C.FunAbs t (C.Set f body))) used4

sigmaPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
sigmaPCUnfold aliases recursive alpha beta used =
  let (s, used1) = freshVar "s" (C.setTy alpha) used
      (t, used2) = freshVar "t" (C.FunTy alpha (C.setTy beta)) used1
      (p, used3) = freshVar "p" (C.ProdTy alpha beta) used2
      fstP = C.FunApp (C.FstPC alpha beta) p
      sndP = C.FunApp (C.SndPC alpha beta) p
      body = C.And (C.In fstP s) (C.In sndP (C.FunApp t fstP))
   in expandResult aliases recursive (C.FunAbs s (C.FunAbs t (C.Set p body))) used3

streamsPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
streamsPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      (s, used1) = freshVar "s" sequenceTy used
      body = C.And (C.In s (C.SequencesPC beta)) (C.TOTAL s)
   in expandResult aliases recursive (C.Set s body) used1

listsPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
listsPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      (s, used1) = freshVar "s" sequenceTy used
      (n, used2) = freshVar "n" alpha used1
      (m, used3) = freshVar "m" alpha used2
      definedAtM = C.IsDef (C.FunApp s m)
      beforeLength = C.LE m (C.FunApp predecessorExpression n)
      finite = C.ForsomeQTy n naturalNumbers (C.ForallQTy m naturalNumbers (C.Iff definedAtM beforeLength))
      body = C.And (C.In s (C.SequencesPC beta)) finite
   in expandResult aliases recursive (C.Set s body) used3

consPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
consPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      (x, used1) = freshVar "x" beta used
      (s, used2) = freshVar "s" sequenceTy used1
      (n, used3) = freshVar "n" alpha used2
      zero = C.Con "0" alpha
      body = C.If (C.Eq n zero) x (C.FunApp s (C.FunApp predecessorExpression n))
      expr = C.FunAbs x (C.FunAbsQTy s (C.SequencesPC beta) (C.FunAbsQTy n naturalNumbers body))
   in expandResult aliases recursive expr used3

headPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
headPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      (s, used1) = freshVar "s" sequenceTy used
      (x, used2) = freshVar "x" beta used1
      (t, used3) = freshVar "t" sequenceTy used2
      witness = C.ForsomeQTy t (C.SequencesPC beta) (C.Eq s (C.Cons x t))
      expr = C.FunAbsQTy s (C.SequencesPC beta) (C.DefDes x witness)
   in expandResult aliases recursive expr used3

tailPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
tailPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      (s, used1) = freshVar "s" sequenceTy used
      (t, used2) = freshVar "t" sequenceTy used1
      (x, used3) = freshVar "x" beta used2
      witness = C.Forsome x (C.Eq s (C.Cons x t))
      expr = C.FunAbsQTy s (C.SequencesPC beta) (C.DefDesQTy t (C.SequencesPC beta) witness)
   in expandResult aliases recursive expr used3

lenPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
lenPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      functionTy = C.FunTy sequenceTy alpha
      (f, used1) = freshVar "f" functionTy used
      (x, used2) = freshVar "x" beta used1
      (s, used3) = freshVar "s" sequenceTy used2
      zero = C.Con "0" alpha
      one = C.Con "1" alpha
      plus = C.Con "+" (C.FunTy alpha (C.FunTy alpha alpha))
      emptyEquation = C.Eq (C.FunApp f (C.NilPC beta)) zero
      consEquation =
        C.Eq
          (C.FunApp f (C.Cons x s))
          (C.Bin (C.FunApp f s) plus one)
      recursiveEquation = C.Forall x (C.ForallQTy s (C.ListsPC beta) consEquation)
      functionQTy = C.FunQTyQQ (C.ListsPC beta) naturalNumbers
      expr = C.DefDesQTy f functionQTy (C.And emptyEquation recursiveEquation)
   in expandResult aliases recursive expr used3

appendPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
appendPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      functionTy = C.FunTy sequenceTy (C.FunTy sequenceTy sequenceTy)
      (f, used1) = freshVar "f" functionTy used
      (emptyTail, used2) = freshVar "t" sequenceTy used1
      (x, used3) = freshVar "x" beta used2
      (s, used4) = freshVar "s" sequenceTy used3
      (t, used5) = freshVar "t" sequenceTy used4
      emptyEquation = C.ForallQTy emptyTail (C.ListsPC beta) (C.Eq (app2 f (C.NilPC beta) emptyTail) emptyTail)
      recursiveEquation =
        C.Eq
          (app2 f (C.Cons x s) t)
          (C.Cons x (app2 f s t))
      recursion = C.Forall x (C.ForallQTy s (C.ListsPC beta) (C.ForallQTy t (C.ListsPC beta) recursiveEquation))
      lists = C.ListsPC beta
      functionQTy = C.FunQTyQQ lists (C.FunQTyQQ lists lists)
      expr = C.DefDesQTy f functionQTy (C.And emptyEquation recursion)
   in expandResult aliases recursive expr used5

nlistsPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
nlistsPCUnfold aliases recursive alpha beta used =
  let sequenceTy = C.FunTy alpha beta
      (n, used1) = freshVar "n" alpha used
      (s, used2) = freshVar "s" sequenceTy used1
      body = C.And (C.In s (C.ListsPC beta)) (C.Eq (C.Len s) n)
      expr = C.FunAbsQTy n naturalNumbers (C.Set s body)
   in expandResult aliases recursive expr used2

sequenceIndexType :: C.Type
sequenceIndexType = C.BaseTy "R"

naturalNumbers :: C.Expr
naturalNumbers = C.Con "N" (C.SetTy sequenceIndexType)

predecessorExpression :: C.Expr
predecessorExpression =
  let x = C.Var "x" sequenceIndexType
      zero = C.Con "0" sequenceIndexType
      one = C.Con "1" sequenceIndexType
      sub = C.Con "sub" (C.FunTy sequenceIndexType (C.FunTy sequenceIndexType sequenceIndexType))
      body = C.If (C.NEq x zero) (C.Bin x sub one) (C.BotPC sequenceIndexType)
   in C.FunAbsQTy x naturalNumbers body

realType :: C.Type
realType = C.BaseTy "R"

binaryRealType :: C.Type -> C.Type
binaryRealType resultType = C.FunTy realType (C.FunTy realType resultType)

realLimitUnfold :: String -> C.PreparedAliasEnvironment -> Bool -> C.Expr -> C.Expr -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
realLimitUnfold constantName environment recursive variable at body used =
  let aliases = C.preparedAliasDefinitions environment
      (variable', body', used1) = protectPreparedBinder environment variable body used
      limitType = C.FunTy (C.FunTy realType realType) (C.FunTy realType realType)
      expr = app2 (C.Con constantName limitType) (C.FunAbs variable' body') at
   in expandResult aliases recursive expr used1

setOpPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
setOpPCUnfold aliases recursive alpha beta gamma used =
  let operationTy = C.FunTy (C.ProdTy alpha beta) gamma
      setPairTy = C.ProdTy (C.setTy alpha) (C.setTy beta)
      (f, used1) = freshVar "f" operationTy used
      (p, used2) = freshVar "p" setPairTy used1
      (z, used3) = freshVar "z" gamma used2
      (x, used4) = freshVar "x" alpha used3
      (y, used5) = freshVar "y" beta used4
      fstP = C.FunApp (C.FstPC (C.setTy alpha) (C.setTy beta)) p
      sndP = C.FunApp (C.SndPC (C.setTy alpha) (C.setTy beta)) p
      membership =
        C.ForsomeQTy
          x
          fstP
          (C.ForsomeQTy y sndP (C.Eq z (C.FunApp f (C.OrdPair x y))))
      expr = C.FunAbs f (C.FunAbs p (C.Set z membership))
   in expandResult aliases recursive expr used5

funCompPairPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
funCompPairPCUnfold aliases recursive alpha beta gamma used =
  let firstFunTy = C.FunTy alpha beta
      secondFunTy = C.FunTy beta gamma
      pairTy = C.ProdTy firstFunTy secondFunTy
      (p, used1) = freshVar "p" pairTy used
      (x, used2) = freshVar "x" alpha used1
      fstP = C.FunApp (C.FstPC firstFunTy secondFunTy) p
      sndP = C.FunApp (C.SndPC firstFunTy secondFunTy) p
      expr = C.FunAbs p (C.FunAbs x (C.FunApp sndP (C.FunApp fstP x)))
   in expandResult aliases recursive expr used2

funAppPairPCUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> UsedNames -> (C.Expr, UsedNames)
funAppPairPCUnfold aliases recursive alpha beta used =
  let functionTy = C.FunTy alpha beta
      pairTy = C.ProdTy functionTy alpha
      (p, used1) = freshVar "p" pairTy used
      fstP = C.FunApp (C.FstPC functionTy alpha) p
      sndP = C.FunApp (C.SndPC functionTy alpha) p
      expr = C.FunAbs p (C.FunApp fstP sndP)
   in expandResult aliases recursive expr used1

monoidUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Expr -> C.Expr -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
monoidUnfold aliases recursive alpha carrier operation identity used =
  let (x, used1) = freshVar "x" alpha used
      (y, used2) = freshVar "y" alpha used1
      (z, used3) = freshVar "z" alpha used2
      applyOperation left right = C.FunApp operation (C.OrdPair left right)
      operationQuasitype = C.FunQTyQQ (C.ProdQTyQQ carrier carrier) carrier
      associativity =
        C.ForallQTy
          x
          carrier
          ( C.ForallQTy
              y
              carrier
              ( C.ForallQTy
                  z
                  carrier
                  ( C.Eq
                      (applyOperation x (applyOperation y z))
                      (applyOperation (applyOperation x y) z)
                  )
              )
          )
      identityLaw =
        C.ForallQTy
          x
          carrier
          (C.Eq2 (applyOperation identity x) (applyOperation x identity) x)
      expr =
        foldAnd
          [ C.IsDef carrier,
            C.NEq carrier (C.EmpSetPC alpha),
            C.IsDefInQTy operation operationQuasitype,
            C.IsDefInQTy identity carrier,
            associativity,
            identityLaw
          ]
   in expandResult aliases recursive expr used3

comMonoidUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Expr -> C.Expr -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
comMonoidUnfold aliases recursive alpha carrier operation identity used =
  let (x, used1) = freshVar "x" alpha used
      (y, used2) = freshVar "y" alpha used1
      applyOperation left right = C.FunApp operation (C.OrdPair left right)
      commutativity =
        C.ForallQTy
          x
          carrier
          (C.ForallQTy y carrier (C.Eq (applyOperation x y) (applyOperation y x)))
      expr = C.And (C.MONOID carrier operation identity) commutativity
   in expandResult aliases recursive expr used2

monActionUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> C.Expr -> C.Expr -> C.Expr -> C.Expr -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
monActionUnfold aliases recursive alpha beta monoidCarrier actedCarrier monoidOperation identity action used =
  let (x, used1) = freshVar "x" alpha used
      (y, used2) = freshVar "y" alpha used1
      (s, used3) = freshVar "s" beta used2
      applyMonoidOperation left right = C.FunApp monoidOperation (C.OrdPair left right)
      applyAction monoidValue actedValue = C.FunApp action (C.OrdPair monoidValue actedValue)
      actionQuasitype = C.FunQTyQQ (C.ProdQTyQQ monoidCarrier actedCarrier) actedCarrier
      associativity =
        C.ForallQTy
          x
          monoidCarrier
          ( C.ForallQTy
              y
              monoidCarrier
              ( C.ForallQTy
                  s
                  actedCarrier
                  ( C.Eq
                      (applyAction x (applyAction y s))
                      (applyAction (applyMonoidOperation x y) s)
                  )
              )
          )
      identityLaw =
        C.ForallQTy s actedCarrier (C.Eq (applyAction identity s) s)
      expr =
        foldAnd
          [ C.MONOID monoidCarrier monoidOperation identity,
            C.IsDef actedCarrier,
            C.NEq actedCarrier (C.EmpSetPC beta),
            C.IsDefInQTy action actionQuasitype,
            associativity,
            identityLaw
          ]
   in expandResult aliases recursive expr used3

monHomomUnfold :: C.AliasEnvironment -> Bool -> C.Type -> C.Type -> C.Expr -> C.Expr -> C.Expr -> C.Expr -> C.Expr -> C.Expr -> C.Expr -> UsedNames -> (C.Expr, UsedNames)
monHomomUnfold aliases recursive alpha beta sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism used =
  let (x, used1) = freshVar "x" alpha used
      (y, used2) = freshVar "y" alpha used1
      applySource left right = C.FunApp sourceOperation (C.OrdPair left right)
      applyTarget left right = C.FunApp targetOperation (C.OrdPair left right)
      applyHomomorphism value = C.FunApp homomorphism value
      preservation =
        C.ForallQTy
          x
          sourceCarrier
          ( C.ForallQTy
              y
              sourceCarrier
              ( C.Eq
                  (applyHomomorphism (applySource x y))
                  (applyTarget (applyHomomorphism x) (applyHomomorphism y))
              )
          )
      expr =
        foldAnd
          [ C.MONOID sourceCarrier sourceOperation sourceIdentity,
            C.MONOID targetCarrier targetOperation targetIdentity,
            C.IsDefInQTy homomorphism (C.FunQTyQQ sourceCarrier targetCarrier),
            preservation,
            C.Eq (applyHomomorphism sourceIdentity) targetIdentity
          ]
   in expandResult aliases recursive expr used2

boolIf :: C.Expr -> C.Expr -> C.Expr -> C.Expr
boolIf cond thenExpr elseExpr =
  C.And
    (C.Impl cond thenExpr)
    (C.Impl (C.Neg cond) elseExpr)

bottom :: C.Type -> C.Expr
bottom = C.BotPC

leConst :: C.Type -> C.Expr
leConst ty =
  C.Con "<=" (C.FunTy ty (C.FunTy ty C.BoolTy))

app2 :: C.Expr -> C.Expr -> C.Expr -> C.Expr
app2 f x y =
  C.FunApp (C.FunApp f x) y

app3 :: C.Expr -> C.Expr -> C.Expr -> C.Expr -> C.Expr
app3 f x y z =
  C.FunApp (app2 f x y) z

applyAll :: C.Expr -> [C.Expr] -> C.Expr
applyAll =
  foldl C.FunApp

foldAnd :: [C.Expr] -> C.Expr
foldAnd [] = C.TruePC
foldAnd [e] = e
foldAnd (e : es) = C.And e (foldAnd es)

foldOr :: [C.Expr] -> C.Expr
foldOr [] = C.FalsePC
foldOr [e] = e
foldOr (e : es) = C.Or e (foldOr es)

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs (x : xs) = [(x, y) | y <- xs] ++ pairs xs

freshVars :: [(String, C.Type)] -> UsedNames -> ([C.Expr], UsedNames)
freshVars [] used = ([], used)
freshVars ((base, ty) : rest) used =
  let (v, used1) = freshVar base ty used
      (vs, used2) = freshVars rest used1
   in (v : vs, used2)

freshVar :: String -> C.Type -> UsedNames -> (C.Expr, UsedNames)
freshVar base ty used =
  let name = head [candidate | candidate <- candidates base, candidate `notElem` used]
   in (C.Var name ty, name : used)

renameBound :: String -> C.Type -> String -> C.Expr -> C.Expr
renameBound oldName oldType newName expr =
  case expr of
    C.AliasRef _ -> expr
    C.Var name ty ->
      if name == oldName && ty == oldType then C.Var newName ty else expr
    C.FunAbs v body -> renameBinderScoped oldName oldType newName v body C.FunAbs
    C.DefDes v body -> renameBinderScoped oldName oldType newName v body C.DefDes
    C.Forall v body -> renameBinderScoped oldName oldType newName v body C.Forall
    C.Forsome v body -> renameBinderScoped oldName oldType newName v body C.Forsome
    C.ForsomeU v body -> renameBinderScoped oldName oldType newName v body C.ForsomeU
    C.Set v body -> renameBinderScoped oldName oldType newName v body C.Set
    C.FunAbsQTy v q body -> renameBinderScoped3 oldName oldType newName v q body C.FunAbsQTy
    C.ForallQTy v q body -> renameBinderScoped3 oldName oldType newName v q body C.ForallQTy
    C.ForsomeQTy v q body -> renameBinderScoped3 oldName oldType newName v q body C.ForsomeQTy
    C.DefDesQTy v q body -> renameBinderScoped3 oldName oldType newName v q body C.DefDesQTy
    C.Pi v q r -> renameBinderScoped3 oldName oldType newName v q r C.Pi
    C.Sigma v q r -> renameBinderScoped3 oldName oldType newName v q r C.Sigma
    C.Sum v lower upper body -> renameRealBinderScoped4 oldName oldType newName v lower upper body C.Sum
    C.Prod v lower upper body -> renameRealBinderScoped4 oldName oldType newName v lower upper body C.Prod
    C.Lim v at body -> renameBinderScoped3 oldName oldType newName v at body C.Lim
    C.RightLim v at body -> renameBinderScoped3 oldName oldType newName v at body C.RightLim
    C.LeftLim v at body -> renameBinderScoped3 oldName oldType newName v at body C.LeftLim
    C.LimSeq v body -> renameBinderScoped oldName oldType newName v body C.LimSeq
    C.Integral lower upper body v ->
      let rebuild variable lower' upper' body' = C.Integral lower' upper' body' variable
       in renameRealBinderScoped4 oldName oldType newName v lower upper body rebuild
    C.IterCat v lower upper body -> renameRealBinderScoped4 oldName oldType newName v lower upper body C.IterCat
    _ ->
      case C.mapCompactChildrenM (Right . renameBound oldName oldType newName) expr of
        Left msg -> error msg
        Right expr' -> expr'

renameBinderScoped :: String -> C.Type -> String -> C.Expr -> C.Expr -> (C.Expr -> C.Expr -> C.Expr) -> C.Expr
renameBinderScoped oldName oldType newName binder body rebuild =
  case binder of
    C.Var name ty
      | name == oldName && ty == oldType -> rebuild binder body
    _ -> rebuild binder (renameBound oldName oldType newName body)

renameBinderScoped3 :: String -> C.Type -> String -> C.Expr -> C.Expr -> C.Expr -> (C.Expr -> C.Expr -> C.Expr -> C.Expr) -> C.Expr
renameBinderScoped3 oldName oldType newName binder q body rebuild =
  case binder of
    C.Var name ty
      | name == oldName && ty == oldType -> rebuild binder (renameBound oldName oldType newName q) body
    _ -> rebuild binder (renameBound oldName oldType newName q) (renameBound oldName oldType newName body)

renameRealBinderScoped4 :: String -> C.Type -> String -> C.Expr -> C.Expr -> C.Expr -> C.Expr -> (C.Expr -> C.Expr -> C.Expr -> C.Expr -> C.Expr) -> C.Expr
renameRealBinderScoped4 oldName oldType newName binder lower upper body rebuild =
  case binder of
    C.Var name ty
      | name == oldName && ty == oldType -> rebuild binder (renameBound oldName oldType newName lower) (renameBound oldName oldType newName upper) body
    _ -> rebuild binder (renameBound oldName oldType newName lower) (renameBound oldName oldType newName upper) (renameBound oldName oldType newName body)

candidates :: String -> [String]
candidates base =
  base : [base ++ "_" ++ show n | n <- [(1 :: Int) ..]]

varType :: C.Expr -> C.Type
varType (C.Var _ ty) = ty
varType _ = error "expected a variable"

setElementType :: C.Type -> C.Type
setElementType ty =
  case C.setElementTypeResult ty of
    Just elemTy -> elemTy
    Nothing -> error ("expected a set type, got " ++ show ty)
