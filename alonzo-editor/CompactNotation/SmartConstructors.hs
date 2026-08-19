{-# LANGUAGE DeriveDataTypeable #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use record patterns" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Replace case with maybe" #-}

module CompactNotation.SmartConstructors where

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
    concat,
    concatMap,
    error,
    elem,
    filter,
    fst,
    foldr1,
    length,
    map,
    notElem,
    null,
    reverse,
    snd,
    ($),
    (&&),
    (++),
    (.),
    (>),
    (>=),
    (-),
    otherwise,
  )

import Data.Data (Data, cast, gmapM, gmapQ)
import Data.List (intercalate)
import CompactNotation.Ast
import CompactNotation.TypeChecking

checkedCompact :: Expr -> Expr
checkedCompact c =
  case typeCheckCompact c of
    Right _ -> c
    Left err -> error (typeCheckErrorMessage err)

eq :: Expr -> Expr -> Expr
eq e1 e2 = case getType e1 == getType e2 of
  True -> Eq e1 e2
  False -> error "Types must be the same in an equality"

funApp ::
  Expr ->
  Expr ->
  Expr
funApp fun exp =
  case functionType (getType fun) of
    Just (a, _) -> case getType exp == a of
      True -> FunApp fun exp
      False -> error "Function must be applied to correct type"
    Nothing -> error "First expression in function application must be of function type"

funAbs ::
  Expr ->
  Expr ->
  Expr
funAbs (Var s t) exp = FunAbs (Var s t) exp
funAbs _ _ = error "First expression in function abstraction must be a variable"

defDes ::
  Expr ->
  Expr ->
  Expr
defDes (Var s t) exp =
  if t == BoolTy
    then error "Variable in definite description must not be of type BoolTy"
    else checkExp (Var s t) exp
  where
    checkExp v e =
      if getType e == BoolTy
        then DefDes v e
        else error "Second expression in definite description must be of type BoolTy"
defDes _ _ = error "First argument of definite description must be a variable"

conj ::
  Expr ->
  Expr ->
  Expr
conj a b = case getType a == BoolTy && getType b == BoolTy of
  True -> And a b
  False -> error "both expressions in conjunction must be of type BoolTy"

impl ::
  Expr ->
  Expr ->
  Expr
impl a b = case getType a == BoolTy && getType b == BoolTy of
  True -> Impl a b
  False -> error "both expressions in implication must be of type BoolTy"

disj ::
  Expr ->
  Expr ->
  Expr
disj a b = case getType a == BoolTy && getType b == BoolTy of
  True -> Or a b
  False -> error "both expressions in disjunction must be of type BoolTy"

neg ::
  Expr ->
  Expr
neg e =
  if getType e == BoolTy
    then Neg e
    else error "expression in negation must be of type BoolTy"

ifE ::
  Expr ->
  Expr ->
  Expr ->
  Expr
ifE cond e1 e2 =
  if getType cond == BoolTy
    then case getType e1 == getType e2 of
      True -> If cond e1 e2
      False -> error "types of second and third arguments in If constructor must match"
    else error "type of first argument of If constructor must be BoolTy"

binOp ::
  Expr ->
  Expr ->
  Expr ->
  Expr
binOp e1 op e2 = case getType e1 == getType e2 of
  True -> case binOpResultType (getType e1) (getType op) of
    Just _ -> Bin e1 op e2
    Nothing -> error "second argument must be a function of two variables of the same type or of a ProdTy of the same type"
  False -> error "types of operands must match"

iff ::
  Expr ->
  Expr ->
  Expr
iff e1 e2 = case getType e1 == BoolTy && getType e2 == BoolTy of
  True -> Iff e1 e2
  False -> error "both expressions in iff must be of type BoolTy"

nEq ::
  Expr ->
  Expr ->
  Expr
nEq e1 e2 = case getType e1 == getType e2 of
  True -> NEq e1 e2
  False -> error "expressions in inequality must have same type"

lE ::
  Expr ->
  Expr ->
  Expr
lE e1 e2 = case getType e1 == getType e2 of
  True -> LE e1 e2
  False -> error "expressions being compared must have same type"

lT ::
  Expr ->
  Expr ->
  Expr
lT e1 e2 = case getType e1 == getType e2 of
  True -> LT e1 e2
  False -> error "expressions being compared must have same type"

gT ::
  Expr ->
  Expr ->
  Expr
gT e1 e2 = case getType e1 == getType e2 of
  True -> GT e1 e2
  False -> error "expressions being compared must have same type"

gE ::
  Expr ->
  Expr ->
  Expr
gE e1 e2 = case getType e1 == getType e2 of
  True -> GE e1 e2
  False -> error "expressions being compared must have same type"

eq3 ::
  Expr ->
  Expr ->
  Expr ->
  Expr
eq3 e1 e2 e3 = case getType e1 == getType e2 && getType e2 == getType e3 of
  True -> Eq2 e1 e2 e3
  False -> error "all the expressions being compared must be of same type"

binOp3 ::
  Expr ->
  Expr ->
  Expr ->
  Expr ->
  Expr ->
  Expr
binOp3 e1 op1 e2 op2 e3 = case getType e1 == getType e2 && getType e2 == getType e3 of
  True -> case checkOpType e1 op1 && checkOpType e2 op2 of
    True -> Bin2 e1 op1 e2 op2 e3
    False -> error "operator type mismatch"
  False -> error "types of all 3 operands must match"
  where
    checkOpType expr op = boolBinOpForTypeResult (getType expr) (getType op)

forAll ::
  Expr ->
  Expr ->
  Expr
forAll v e = case v of
  (Var _ _) ->
    if getType e == BoolTy
      then Forall v e
      else error "second expression in forall must be of type BoolTy"
  _ -> error "forall quantifier must have a variable first"

exists ::
  Expr ->
  Expr ->
  Expr
exists v e = case v of
  (Var _ _) ->
    if getType e == BoolTy
      then Forsome v e
      else error "second expression in existential quantifier must be of type BoolTy"
  _ -> error "existential quantifier must have a variable first"

existsU ::
  Expr ->
  Expr ->
  Expr
existsU v e = case v of
  (Var _ _) ->
    if getType e == BoolTy
      then ForsomeU v e
      else error "second expression in unique existential quantifier must be of type BoolTy"
  _ -> error "unique existential quantifier must have a variable first"

undefExpr ::
  Type ->
  Expr
undefExpr t = BotPC t

emptyFunc ::
  Type ->
  Type ->
  Expr
emptyFunc t1 t2 =
  if t2 == BoolTy
    then error "second type must not be BoolTy"
    else EmpFunPC t1 t2

qEqual ::
  Expr ->
  Expr ->
  Expr
qEqual e1 e2 = case (getType e1) == (getType e2) of
  True -> QEq e1 e2
  False -> error "expressions in quasi-equality must have same type"

qNEqual ::
  Expr ->
  Expr ->
  Expr
qNEqual e1 e2 = case (getType e1) == (getType e2) of
  True -> NQEq e1 e2
  False -> error "expressions in quasi-inequality must have same type"

element ::
  Expr ->
  Expr ->
  Expr
element e set = case getType set == setTy (getType e) of
  True -> In e set
  False -> error "expression and set have mismatched types"

nElement ::
  Expr ->
  Expr ->
  Expr
nElement e set = case getType set == setTy (getType e) of
  True -> NIn e set
  False -> error "expression and set have mismatched types"

setComp ::
  Expr ->
  Expr ->
  Expr
setComp v e = case v of
  (Var _ _) ->
    if getType e == BoolTy
      then Set v e
      else error "set compmrehension must take in a boolean expression second"
  _ -> error "set comprehension must take in a variable first"

finiteSet ::
  Int ->
  Type ->
  Expr
finiteSet n t = case n > 0 of
  True -> FinSetPC n t
  False -> error "enumerated set must have positive size"

finiteSetLit ::
  [Expr] ->
  Expr
finiteSetLit (e : es) = case length (filter (\x -> getType x == getType e) (e : es)) == length (e : es) of
  True -> FinSet (e : es)
  False -> error "all expressions in enumerated set literal must have same type"
finiteSetLit [] = error "enumerated set literal must have at least one expression"

setDifference ::
  Type ->
  Expr
setDifference = SetDiffPC

subsetEq ::
  Type ->
  Expr
subsetEq = SubseteqPC

subsetLE :: Expr -> Expr -> Expr
subsetLE = subsetComparison SubsetLE

subsetGE :: Expr -> Expr -> Expr
subsetGE = subsetComparison SubsetGE

subsetLT :: Expr -> Expr -> Expr
subsetLT = subsetComparison SubsetLT

subsetGT :: Expr -> Expr -> Expr
subsetGT = subsetComparison SubsetGT

subsetComparison :: (Expr -> Expr -> Expr) -> Expr -> Expr -> Expr
subsetComparison constructor e1 e2 =
  if getType e1 == getType e2
    then case setElementTypeResult (getType e1) of
      Just _ -> constructor e1 e2
      Nothing -> error "expressions being compared must be sets"
    else error "sets being compared must have the same type"

-- Table 6.6 (Simple Type Theory)

fstPC :: Type -> Type -> Expr
fstPC = FstPC

sndPC :: Type -> Type -> Expr
sndPC = SndPC

-- Table 6.7 (Simple Type Theory)

idFun ::
  Type ->
  Expr
idFun = IdFunPC

dom ::
  Type ->
  Type ->
  Expr
dom = DomPC

ran ::
  Type ->
  Type ->
  Expr
ran = RanPC

subfunEq ::
  Type ->
  Type ->
  Expr
subfunEq = SubfuneqPC

subfunLE :: Expr -> Expr -> Expr
subfunLE = subfunComparison SubfunLE

subfunGE :: Expr -> Expr -> Expr
subfunGE = subfunComparison SubfunGE

subfunLT :: Expr -> Expr -> Expr
subfunLT = subfunComparison SubfunLT

subfunGT :: Expr -> Expr -> Expr
subfunGT = subfunComparison SubfunGT

subfunComparison :: (Expr -> Expr -> Expr) -> Expr -> Expr -> Expr
subfunComparison constructor f g =
  if getType f == getType g
    then case functionType (getType f) of
      Just _ -> constructor f g
      Nothing -> error "expressions being compared must be functions"
    else error "functions being compared must have the same type"

funCompPC :: Type -> Type -> Type -> Expr
funCompPC = FunCompPC

funComp ::
  Expr ->
  Expr ->
  Expr
funComp f1 f2 =
  case (functionType (getType f1), functionType (getType f2)) of
    (Just (_, t2), Just (t3, _)) ->
      if t2 == t3 then FunComp f1 f2 else error "function types not matching in function composition"
    _ -> error "both arguments to function composition must be functions"

restrictPC ::
  Type ->
  Type ->
  Expr
restrictPC = RestrictPC

restrict ::
  Expr ->
  Expr ->
  Expr
restrict f s =
  case functionType (getType f) of
    Just (t1, _) -> case getType s == setTy t1 of
      True -> Restrict f s
      False -> error "second argument to restriction must be a set of the correct type"
    Nothing -> error "first argument to restriction must be a function"

-- Table 6.8 (Simple Type Theory)

total ::
  Expr ->
  Expr
total f =
  case functionType (getType f) of
    Just _ -> TOTAL f
    Nothing -> error "argument in TOTAL constructor must be of type FunTy"

total2 ::
  Expr ->
  Expr
total2 f =
  case binaryFunctionType (getType f) of
    Just _ -> TOTAL2 f
    Nothing -> error "argument in TOTAL2 constructor must be a function with 2 arguments"

surj ::
  Expr ->
  Expr
surj f =
  case functionType (getType f) of
    Just _ -> SURJ f
    Nothing -> error "argument in SURJ constructor must be of type FunTy"

surj2 ::
  Expr ->
  Expr
surj2 f =
  case binaryFunctionType (getType f) of
    Just _ -> SURJ2 f
    Nothing -> error "argument in SURJ2 constructor must be a function with 2 arguments"

inj ::
  Expr ->
  Expr
inj f =
  case functionType (getType f) of
    Just _ -> INJ f
    Nothing -> error "argument in INJ constructor must be of type FunTy"

inj2 ::
  Expr ->
  Expr
inj2 f =
  case binaryFunctionType (getType f) of
    Just _ -> INJ2 f
    Nothing -> error "argument in INJ2 constructor must be a function with 2 arguments"

bij ::
  Expr ->
  Expr
bij f =
  case functionType (getType f) of
    Just _ -> BIJ f
    Nothing -> error "argument in BIJ constructor must be of type FunTy"

distinct ::
  [Expr] ->
  Expr
distinct (e : es) = case length (e : es) >= 2 of
  True -> case length (filter (\x -> getType x == getType e) (e : es)) == length (e : es) of
    True -> DISTINCT (e : es)
    False -> error "all expressions in DISTINCT must have same type"
  False -> error "DISTINCT must have at least two expressions"
distinct [] = error "DISTINCT must have at least two expressions"

-- Table 6.9 (Simple Type Theory)

qFunAbs ::
  Expr ->
  Expr ->
  Expr ->
  Expr
qFunAbs v r e = case v of
  (Var s t) -> case getType r == setTy t of
    True -> FunAbsQTy v r e
    False -> error "quasitype function abstraction must have matching variable and quasitype types"
  _ -> error "first argument for quasitype function abstraction must be a Var"

qForAll ::
  Expr ->
  Expr ->
  Expr ->
  Expr
qForAll v r e = case v of
  (Var s t) -> case getType r == setTy t of
    True ->
      if getType e == BoolTy
        then ForallQTy v r e
        else error "expression in quasitype forall must be of type BoolTy"
    False -> error "quasitype forall must have matching variable and quasitype types"
  _ -> error "first argument for quasitype forall must be a Var"

qExists ::
  Expr ->
  Expr ->
  Expr ->
  Expr
qExists v r e = case v of
  (Var s t) -> case getType r == setTy t of
    True ->
      if getType e == BoolTy
        then ForsomeQTy v r e
        else error "expression in quasitype existential quantifier must be of type BoolTy"
    False -> error "quasitype existential quantifier must have matching variable and quasitype types"
  _ -> error "first argument for quasitype existential quantifier must be a Var"

qDefDes ::
  Expr ->
  Expr ->
  Expr ->
  Expr
qDefDes v r e = case v of
  (Var _ t) ->
    if t == BoolTy
      then error "variable in quasitype definite description must not be of type BoolTy"
      else case getType r == setTy t of
        True ->
          if getType e == BoolTy
            then DefDesQTy v r e
            else error "expression in quasitype definite description must be of type BoolTy"
        False -> error "quasitype definite description must have matching variable and quasitype types"
  _ -> error "first argument for quasitype definite description must be a Var"

qDefinedIn ::
  Expr ->
  Expr ->
  Expr
qDefinedIn e r = case getType r == setTy (getType e) of
  True -> IsDefInQTy e r
  False -> error "definedIn quasitype expression must have quasitype matching the expression type"

qUndefinedIn ::
  Expr ->
  Expr ->
  Expr
qUndefinedIn e r = case getType r == setTy (getType e) of
  True -> IsUndefInQTy e r
  False -> error "undefinedIn quasitype expression must have quasitype matching the expression type"

qFunTy ::
  Expr ->
  Expr ->
  Expr
qFunTy q1 q2 = checkedCompact (FunQTyQQ q1 q2)

qUFunTy ::
  Type ->
  Expr ->
  Expr
qUFunTy t1 q2 = checkedCompact (FunQTyTQ t1 q2)

qFunTyU ::
  Expr ->
  Type ->
  Expr
qFunTyU q1 t2 = checkedCompact (FunQTyQT q1 t2)

qProdTy ::
  Expr ->
  Expr ->
  Expr
qProdTy q1 q2 = checkedCompact (ProdQTyQQ q1 q2)

qUProdTy ::
  Type ->
  Expr ->
  Expr
qUProdTy t1 q2 = checkedCompact (ProdQTyTQ t1 q2)

qProdTyU ::
  Expr ->
  Type ->
  Expr
qProdTyU q1 t2 = checkedCompact (ProdQTyQT q1 t2)

qTOTALON ::
  Expr ->
  Expr ->
  Expr ->
  Expr
qTOTALON f q r = checkedCompact (TOTAL_ON f q r)

qTOTALON2 ::
  Expr ->
  Expr ->
  Expr ->
  Expr ->
  Expr
qTOTALON2 f q r s = checkedCompact (TOTAL_ON2 f q r s)

qSURJON ::
  Expr ->
  Expr ->
  Expr ->
  Expr
qSURJON f q r = checkedCompact (SURJ_ON f q r)

qSURJON2 ::
  Expr ->
  Expr ->
  Expr ->
  Expr ->
  Expr
qSURJON2 f q r s = checkedCompact (SURJ_ON2 f q r s)

qINJON ::
  Expr ->
  Expr ->
  Expr
qINJON f q = checkedCompact (INJ_ON f q)

qINJON2 :: Expr -> Expr -> Expr -> Expr
qINJON2 f q r = checkedCompact (INJ_ON2 f q r)

qBIJON ::
  Expr ->
  Expr ->
  Expr ->
  Expr
qBIJON f q r = checkedCompact (BIJ_ON f q r)

qINF ::
  Expr ->
  Expr
qINF q = checkedCompact (INF q)

qFIN ::
  Expr ->
  Expr
qFIN q = checkedCompact (FIN q)

qCOUNT ::
  Expr ->
  Expr
qCOUNT q = checkedCompact (COUNT q)

setQTy ::
  Expr ->
  Expr
setQTy q = checkedCompact (SetQTy q)

-- Table 6.10 (Simple Type Theory)

piPC :: Type -> Type -> Expr
piPC = PiPC

piQTy ::
  Expr ->
  Expr ->
  Expr ->
  Expr
piQTy v q r = checkedCompact (Pi v q r)

sigmaPC :: Type -> Type -> Expr
sigmaPC = SigmaPC

sigmaQTy ::
  Expr ->
  Expr ->
  Expr ->
  Expr
sigmaQTy v q r = checkedCompact (Sigma v q r)

-- Table 11.1 (Simple Type Theory)

sequencesPC :: Type -> Expr
sequencesPC = SequencesPC

seqQTy :: Type -> Expr
seqQTy = SeqQTy

streamsPC :: Type -> Expr
streamsPC = StreamsPC

seqInfQTy :: Type -> Expr
seqInfQTy = SeqInfQTy

listsPC :: Type -> Expr
listsPC = ListsPC

seqFinQTy :: Type -> Expr
seqFinQTy = SeqFinQTy

consPC :: Type -> Expr
consPC = ConsPC

cons :: Expr -> Expr -> Expr
cons headExpr tailExpr = checkedCompact (Cons headExpr tailExpr)

headPC :: Type -> Expr
headPC = HeadPC

tailPC :: Type -> Expr
tailPC = TailPC

nilPC :: Type -> Expr
nilPC = NilPC

list :: [Expr] -> Expr
list elements = checkedCompact (List elements)

lenPC :: Type -> Expr
lenPC = LenPC

len :: Expr -> Expr
len sequence = checkedCompact (Len sequence)

appendPC :: Type -> Expr
appendPC = AppendPC

nlistsPC :: Type -> Expr
nlistsPC = NlistsPC

seqNFinQTy :: Type -> Expr -> Expr
seqNFinQTy elementType lengthExpr = checkedCompact (SeqNFinQTy elementType lengthExpr)

-- Table 13.1 (Simple Type Theory)

minus :: Expr -> Expr
minus expr = checkedCompact (Minus expr)

recip :: Expr -> Expr
recip expr = checkedCompact (Recip expr)

frac :: Expr -> Expr -> Expr
frac numerator denominator = checkedCompact (Frac numerator denominator)

abs :: Expr -> Expr
abs expr = checkedCompact (Abs expr)

sqrt :: Expr -> Expr
sqrt expr = checkedCompact (Sqrt expr)

norm :: Expr -> Expr
norm expr = checkedCompact (Norm expr)

sum :: Expr -> Expr -> Expr -> Expr -> Expr
sum variable lower upper body = checkedCompact (Sum variable lower upper body)

prod :: Expr -> Expr -> Expr -> Expr -> Expr
prod variable lower upper body = checkedCompact (Prod variable lower upper body)

lim :: Expr -> Expr -> Expr -> Expr
lim variable at body = checkedCompact (Lim variable at body)

rightLim :: Expr -> Expr -> Expr -> Expr
rightLim variable at body = checkedCompact (RightLim variable at body)

leftLim :: Expr -> Expr -> Expr -> Expr
leftLim variable at body = checkedCompact (LeftLim variable at body)

limSeq :: Expr -> Expr -> Expr
limSeq variable body = checkedCompact (LimSeq variable body)

integral :: Expr -> Expr -> Expr -> Expr -> Expr
integral lower upper body variable = checkedCompact (Integral lower upper body variable)

-- Table 9 (Monoid Theory in Alonzo)

setOpPC :: Type -> Type -> Type -> Expr
setOpPC = SetOpPC

funCompPairPC :: Type -> Type -> Type -> Expr
funCompPairPC = FunCompPairPC

funCompPair :: Expr -> Expr -> Expr
funCompPair f g = checkedCompact (FunCompPair f g)

funAppPairPC :: Type -> Type -> Expr
funAppPairPC = FunAppPairPC

-- Table 10 (Monoid Theory in Alonzo)

monoid :: Expr -> Expr -> Expr -> Expr
monoid carrier operation identity = checkedCompact (MONOID carrier operation identity)

comMonoid :: Expr -> Expr -> Expr -> Expr
comMonoid carrier operation identity = checkedCompact (COM_MONOID carrier operation identity)

monAction :: Expr -> Expr -> Expr -> Expr -> Expr -> Expr
monAction monoidCarrier actedCarrier monoidOperation identity action =
  checkedCompact (MON_ACTION monoidCarrier actedCarrier monoidOperation identity action)

monHomom :: Expr -> Expr -> Expr -> Expr -> Expr -> Expr -> Expr -> Expr
monHomom sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism =
  checkedCompact (MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism)

-- Table 13 (Monoid Theory in Alonzo)

catApp :: Expr -> Expr -> Expr
catApp left right = checkedCompact (CatApp left right)

setCatApp :: Expr -> Expr -> Expr
setCatApp left right = checkedCompact (SetCatApp left right)

iterCat :: Expr -> Expr -> Expr -> Expr -> Expr
iterCat variable lower upper body = checkedCompact (IterCat variable lower upper body)
