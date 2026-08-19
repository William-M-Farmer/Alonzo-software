{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use record patterns" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Replace case with maybe" #-}

module CompactNotation.TypeChecking where

import CompactNotation.Aliasing
import CompactNotation.Ast
import qualified CompactNotation.Builtins as Builtins
import Control.Monad (foldM)
import Control.Monad.State.Strict (StateT, evalStateT, get, put, runStateT)
import Control.Monad.Trans.Class (lift)
import Data.Data (Data, cast, gmapM, gmapQ)
import Data.List (foldl', intercalate)
import qualified Data.Map.Strict as Map
import Data.String (IsString (..))
import Prelude hiding (GT, LT)

data AliasTrace = AliasTrace String String
  deriving (Show, Read, Eq)

aliasTraceName :: AliasTrace -> String
aliasTraceName (AliasTrace name _) = name

aliasTracePath :: AliasTrace -> String
aliasTracePath (AliasTrace _ path) = path

-- (message, path, expected type, actual type, alias-definition trace)
data TypeCheckError = TypeCheckError String String (Maybe Type) (Maybe Type) [AliasTrace]
  deriving (Show, Read, Eq)

instance IsString TypeCheckError where
  fromString msg = TypeCheckError msg "" Nothing Nothing []

typeCheckErrorMessage :: TypeCheckError -> String
typeCheckErrorMessage (TypeCheckError msg _ _ _ _) =
  msg

typeCheckErrorPath :: TypeCheckError -> String
typeCheckErrorPath (TypeCheckError _ path _ _ _) =
  path

typeCheckErrorExpected :: TypeCheckError -> Maybe Type
typeCheckErrorExpected (TypeCheckError _ _ expected _ _) =
  expected

typeCheckErrorActual :: TypeCheckError -> Maybe Type
typeCheckErrorActual (TypeCheckError _ _ _ actual _) =
  actual

typeCheckErrorAliasTrace :: TypeCheckError -> [AliasTrace]
typeCheckErrorAliasTrace (TypeCheckError _ _ _ _ trace) = trace

typeErrorAt :: String -> String -> TypeCheckResult
typeErrorAt path msg =
  Left (TypeCheckError msg path Nothing Nothing [])

typeError :: String -> TypeCheckResult
typeError =
  typeErrorAt ""

-- Mismatch against a definite expected type.
typeMismatch :: String -> Type -> Type -> TypeCheckResult
typeMismatch msg expected actual =
  Left (TypeCheckError (msg ++ " (expected " ++ prettyType expected ++ ", got " ++ prettyType actual ++ ")") "" (Just expected) (Just actual) [])

-- Two sides that must agree but do not.
sidesMismatch :: String -> Type -> Type -> TypeCheckResult
sidesMismatch msg t1 t2 =
  Left (TypeCheckError (msg ++ " (left side has type " ++ prettyType t1 ++ ", right side has type " ++ prettyType t2 ++ ")") "" (Just t1) (Just t2) [])

-- Wrong kind of type, with no single expected type.
gotType :: String -> Type -> TypeCheckResult
gotType msg actual =
  Left (TypeCheckError (msg ++ " (got " ++ prettyType actual ++ ")") "" Nothing (Just actual) [])

setErrorPath :: String -> TypeCheckError -> TypeCheckError
setErrorPath path (TypeCheckError msg "" expected actual trace) =
  TypeCheckError msg path expected actual trace
setErrorPath _ err =
  err

typeCheckCompactWithAliases :: AliasEnvironment -> TypeAliasEnvironment -> Expr -> TypeCheckResult
typeCheckCompactWithAliases aliases typeAliases =
  typeCheckCompactWithAliasesAt aliases typeAliases "root"

typeCheckCompactWithAliasesAt :: AliasEnvironment -> TypeAliasEnvironment -> String -> Expr -> TypeCheckResult
typeCheckCompactWithAliasesAt aliases typeAliases path expr =
  case prepareAliasEnvironment Builtins.predefinedConstantNames aliases typeAliases [expr] of
    Left err -> typeErrorAt "" err
    Right environment ->
      let checker0 = prepareTypeChecker environment
          (checker, result) = typeCheckPreparedAt checker0 path expr
       in preparedResultType checker result

typeCheckCompactWithAliasesUntracked :: AliasEnvironment -> TypeAliasEnvironment -> Expr -> TypeCheckResult
typeCheckCompactWithAliasesUntracked = typeCheckCompactWithAliases

getType ::
  Expr ->
  Type
getType c =
  case typeCheckCompact c of
    Right t -> t
    Left err -> error (typeCheckErrorMessage err)

isCorrectlyTyped :: Expr -> Bool
isCorrectlyTyped c =
  case typeCheckCompact c of
    Right _ -> True
    Left _ -> False

type TypeCheckResult = Either TypeCheckError Type

data PreparedTypeChecker = PreparedTypeChecker
  { typeCheckerEnvironment :: PreparedAliasEnvironment,
    typeCheckerTypeContext :: TypeContext,
    typeCheckerAliasTypes :: Map.Map String (Either TypeCheckError TypeId)
  }
  deriving (Show)

type PreparedTypeCheckResult = Either TypeCheckError TypeId

preparedTypeErrorAt :: String -> String -> PreparedTypeCheckResult
preparedTypeErrorAt path message = Left (TypeCheckError message path Nothing Nothing [])

prepareTypeChecker :: PreparedAliasEnvironment -> PreparedTypeChecker
prepareTypeChecker environment =
  foldl' inferAlias initial (preparedAliasTopologicalOrder environment)
  where
    initial =
      PreparedTypeChecker
        { typeCheckerEnvironment = environment,
          typeCheckerTypeContext = preparedInitialTypeContext (preparedTypes environment),
          typeCheckerAliasTypes = Map.empty
        }

    inferAlias checker name =
      case lookupPreparedAlias name environment of
        Nothing -> checker
        Just body ->
          let (checker', result) = inferPreparedExpressionAt checker "root" body
              cached =
                case result of
                  Left err -> Left (aliasDefinitionError name err)
                  Right typeId -> Right typeId
           in checker' {typeCheckerAliasTypes = Map.insert name cached (typeCheckerAliasTypes checker')}

typeCheckPrepared :: PreparedTypeChecker -> Expr -> (PreparedTypeChecker, PreparedTypeCheckResult)
typeCheckPrepared checker = inferPreparedExpressionAt checker "root"

typeCheckPreparedAt :: PreparedTypeChecker -> String -> Expr -> (PreparedTypeChecker, PreparedTypeCheckResult)
typeCheckPreparedAt = inferPreparedExpressionAt

preparedResultType :: PreparedTypeChecker -> PreparedTypeCheckResult -> TypeCheckResult
preparedResultType _ (Left err) = Left err
preparedResultType checker (Right typeId) = Right (canonicalTypeValue (typeCheckerTypeContext checker) typeId)

resolvePreparedExpressionTypes :: PreparedTypeChecker -> Expr -> Either String (PreparedTypeChecker, Expr)
resolvePreparedExpressionTypes checker expr = do
  (resolved, context) <- resolveRuleTypes (typeCheckerTypeContext checker) expr
  Right (checker {typeCheckerTypeContext = context}, resolved)

resolvePreparedEnvironmentTypes :: PreparedTypeChecker -> Either String (PreparedTypeChecker, PreparedAliasEnvironment)
resolvePreparedEnvironmentTypes checker = do
  (checker', aliases) <- foldM resolveAlias (checker, preparedAliasesByName environment) (preparedAliasNames environment)
  Right (checker', environment {preparedAliasesByName = aliases})
  where
    environment = typeCheckerEnvironment checker
    resolveAlias (currentChecker, aliases) name = do
      let info = aliases Map.! name
      (resolved, context) <- resolveRuleTypes (typeCheckerTypeContext currentChecker) (aliasInfoBody info)
      let info' = info {aliasInfoBody = resolved}
      Right (currentChecker {typeCheckerTypeContext = context}, Map.insert name info' aliases)

inferPreparedExpressionAt :: PreparedTypeChecker -> String -> Expr -> (PreparedTypeChecker, PreparedTypeCheckResult)
inferPreparedExpressionAt checker path expr =
  case expr of
    AliasRef name ->
      case Map.lookup name (typeCheckerAliasTypes checker) of
        Nothing -> (checker, preparedTypeErrorAt path ("Unresolved alias reference: " ++ name))
        Just (Left err) -> (checker, Left (setErrorPath path err))
        Just (Right typeId) -> (checker, Right typeId)
    _ ->
      let children = compactChildPaths path expr
          (checkerAfterChildren, childResult) = inferPreparedChildren checker children
       in case childResult of
            Left err -> (checkerAfterChildren, Left err)
            Right childTypes -> checkPreparedNode checkerAfterChildren path expr childTypes

inferPreparedChildren :: PreparedTypeChecker -> [(String, Expr)] -> (PreparedTypeChecker, Either TypeCheckError [(Expr, TypeId)])
inferPreparedChildren checker [] = (checker, Right [])
inferPreparedChildren checker ((path, child) : rest) =
  let (checker1, childResult) = inferPreparedExpressionAt checker path child
   in case childResult of
        Left err -> (checker1, Left err)
        Right childType ->
          let (checker2, restResult) = inferPreparedChildren checker1 rest
           in case restResult of
                Left err -> (checker2, Left err)
                Right typedRest -> (checker2, Right ((child, childType) : typedRest))

checkPreparedNode :: PreparedTypeChecker -> String -> Expr -> [(Expr, TypeId)] -> (PreparedTypeChecker, PreparedTypeCheckResult)
checkPreparedNode checker path expr childTypes =
  case replaceDirectChildren (map (typedChildStub context) childTypes) expr of
    Left msg -> (checker, preparedTypeErrorAt path msg)
    Right shallow ->
      case resolveRuleTypes context shallow of
        Left msg -> (checker, preparedTypeErrorAt path msg)
        Right (resolvedShallow, context1) ->
          case typeCheckCompactUntracked resolvedShallow of
            Left err ->
              let (context2, canonicalError) = canonicalizeTypeError context1 (setErrorPath path err)
               in (checker {typeCheckerTypeContext = context2}, Left canonicalError)
            Right ruleType ->
              case resolveTypeCanonical context1 ruleType of
                Left msg -> (checker {typeCheckerTypeContext = context1}, preparedTypeErrorAt path msg)
                Right (context2, typeId) ->
                  (checker {typeCheckerTypeContext = context2}, Right typeId)
  where
    context = typeCheckerTypeContext checker

typedChildStub :: TypeContext -> (Expr, TypeId) -> Expr
typedChildStub context (source, typeId) =
  case source of
    Var name _ -> Var name resolved
    _ -> Con "$typed-child" resolved
  where
    resolved = canonicalTypeValue context typeId

replaceDirectChildren :: [Expr] -> Expr -> Either String Expr
replaceDirectChildren replacements expr =
  evalStateT (gmapM replaceChildData expr) replacements

replaceChildData :: Data a => a -> StateT [Expr] (Either String) a
replaceChildData value =
  case cast value of
    Just (_ :: Expr) -> do
      remaining <- get
      case remaining of
        [] -> lift (Left "Internal error while replacing typed expression children.")
        replacement : rest -> do
          put rest
          case cast replacement of
            Just result -> pure result
            Nothing -> lift (Left "Internal error while casting a typed expression child.")
    Nothing -> gmapM replaceChildData value

resolveRuleTypes :: TypeContext -> Expr -> Either String (Expr, TypeContext)
resolveRuleTypes context expr =
  runStateT (gmapM resolveRuleTypeData expr) context

resolveRuleTypeData :: Data a => a -> StateT TypeContext (Either String) a
resolveRuleTypeData value =
  case cast value of
    Just ty -> do
      context <- get
      case resolveTypeCanonical context ty of
        Left msg -> lift (Left msg)
        Right (context', typeId) -> do
          put context'
          case cast (canonicalTypeValue context' typeId) of
            Just result -> pure result
            Nothing -> lift (Left "Internal error while casting a canonical type.")
    Nothing -> gmapM resolveRuleTypeData value

canonicalizeTypeError :: TypeContext -> TypeCheckError -> (TypeContext, TypeCheckError)
canonicalizeTypeError context (TypeCheckError message path expected actual trace) =
  let (context1, expected') = canonicalizeMaybeType context expected
      (context2, actual') = canonicalizeMaybeType context1 actual
   in (context2, TypeCheckError message path expected' actual' trace)

canonicalizeMaybeType :: TypeContext -> Maybe Type -> (TypeContext, Maybe Type)
canonicalizeMaybeType context Nothing = (context, Nothing)
canonicalizeMaybeType context (Just ty) =
  case resolveTypeCanonical context ty of
    Left _ -> (context, Just ty)
    Right (context', typeId) -> (context', Just (canonicalTypeValue context' typeId))

aliasDefinitionError :: String -> TypeCheckError -> TypeCheckError
aliasDefinitionError name (TypeCheckError message path expected actual trace) =
  TypeCheckError message "" expected actual (AliasTrace name path : trace)

typeCheckCompact :: Expr -> TypeCheckResult
typeCheckCompact =
  typeCheckCompactWithAliases [] []

typeCheckCompactAt :: String -> Expr -> TypeCheckResult
typeCheckCompactAt =
  typeCheckCompactWithAliasesAt [] []

compactChildPaths :: String -> Expr -> [(String, Expr)]
compactChildPaths path expr =
  case expr of
    AliasRef _ -> []
  -- Table 4.3 (Simple Type Theory)
    Var _ _ -> []
    Con _ _ -> []
    Eq left right -> binary "left" left "right" right
    FunApp func argument -> binary "func" func "argument" argument
    FunAbs argument body -> binary "argument" argument "body" body
    DefDes variable body -> binary "variable" variable "body" body
    OrdPair a b -> binary "a" a "b" b
  -- Table 6.1 (Simple Type Theory)
    TruePC -> []
    FalsePC -> []
    AndPC -> []
    And a b -> binary "a" a "b" b
    ImplPC -> []
    Impl a b -> binary "a" a "b" b
    NegPC -> []
    Neg child -> unary "expr" child
    OrPC -> []
    Or a b -> binary "a" a "b" b
  -- Table 6.2 (Simple Type Theory)
    Bin left operator right -> ternary "left" left "operator" operator "right" right
    Iff left right -> binary "left" left "right" right
    NEq left right -> binary "left" left "right" right
    LE left right -> binary "left" left "right" right
    GE left right -> binary "left" left "right" right
    LT left right -> binary "left" left "right" right
    GT left right -> binary "left" left "right" right
    Eq2 a b c -> ternary "a" a "b" b "c" c
    Bin2 a op1 b op2 c -> [(sub "a", a), (sub "op1", op1), (sub "b", b), (sub "op2", op2), (sub "c", c)]
  -- Table 6.3 (Simple Type Theory)
    Forall variable body -> binary "variable" variable "body" body
    Forsome variable body -> binary "variable" variable "body" body
    ForsomeU variable body -> binary "variable" variable "body" body
  -- Table 6.4 (Simple Type Theory)
    BotPC _ -> []
    EmpFunPC _ _ -> []
    IsDef child -> unary "expr" child
    IsUndef child -> unary "expr" child
    QEq left right -> binary "left" left "right" right
    NQEq left right -> binary "left" left "right" right
    If condition thenExpr elseExpr -> ternary "condition" condition "thenExpr" thenExpr "elseExpr" elseExpr
  -- Table 6.5 (Simple Type Theory)
    In element set -> binary "element" element "set" set
    NIn element set -> binary "element" element "set" set
    Set variable body -> binary "variable" variable "body" body
    EmpSetPC _ -> []
    EmpSetAltPC _ -> []
    UnivSetPC _ -> []
    FinSetPC _ _ -> []
    FinSet children -> indexed children
    SubseteqPC _ -> []
    SubsetLE left right -> binary "left" left "right" right
    SubsetGE left right -> binary "left" left "right" right
    SubsetLT left right -> binary "left" left "right" right
    SubsetGT left right -> binary "left" left "right" right
    UnionPC _ -> []
    IntersPC _ -> []
    ComplPC _ -> []
    Compl child -> unary "expr" child
    SetDiffPC _ -> []
    -- Table 6.6 (Simple Type Theory)
    Tuple children -> indexed children
    FstPC _ _ -> []
    SndPC _ _ -> []
    -- Table 6.7 (Simple Type Theory)
    IdFunPC _ -> []
    DomPC _ _ -> []
    RanPC _ _ -> []
    SubfuneqPC _ _ -> []
    SubfunLE left right -> binary "left" left "right" right
    SubfunGE left right -> binary "left" left "right" right
    SubfunLT left right -> binary "left" left "right" right
    SubfunGT left right -> binary "left" left "right" right
    FunCompPC _ _ _ -> []
    FunComp f g -> binary "f" f "g" g
    RestrictPC _ _ -> []
    Restrict func set -> binary "func" func "set" set
    -- Table 6.8 (Simple Type Theory)
    TOTAL child -> unary "expr" child
    TOTAL2 child -> unary "expr" child
    SURJ child -> unary "expr" child
    SURJ2 child -> unary "expr" child
    INJ child -> unary "expr" child
    INJ2 child -> unary "expr" child
    BIJ child -> unary "expr" child
    DISTINCT children -> indexed children
    -- Table 6.9 (Simple Type Theory)
    FunAbsQTy variable quasitype body -> ternary "variable" variable "quasitype" quasitype "body" body
    ForallQTy variable quasitype body -> ternary "variable" variable "quasitype" quasitype "body" body
    ForsomeQTy variable quasitype body -> ternary "variable" variable "quasitype" quasitype "body" body
    DefDesQTy variable quasitype body -> ternary "variable" variable "quasitype" quasitype "body" body
    IsDefInQTy child quasitype -> binary "expr" child "quasitype" quasitype
    IsUndefInQTy child quasitype -> binary "expr" child "quasitype" quasitype
    FunQTyPC _ _ -> []
    ProdQTyPC _ _ -> []
    SetQTy quasitype -> unary "quasitype" quasitype
    FunQTyQQ domain codomain -> binary "domain" domain "codomain" codomain
    FunQTyTQ _ codomain -> unary "codomain" codomain
    FunQTyQT domain _ -> unary "domain" domain
    ProdQTyQQ a b -> binary "a" a "b" b
    ProdQTyTQ _ b -> unary "b" b
    ProdQTyQT a _ -> unary "a" a
    TOTAL_ON func domain codomain -> ternary "func" func "domain" domain "codomain" codomain
    TOTAL_ON2 func domain1 domain2 codomain -> [(sub "func", func), (sub "domain1", domain1), (sub "domain2", domain2), (sub "codomain", codomain)]
    SURJ_ON func domain codomain -> ternary "func" func "domain" domain "codomain" codomain
    SURJ_ON2 func domain1 domain2 codomain -> [(sub "func", func), (sub "domain1", domain1), (sub "domain2", domain2), (sub "codomain", codomain)]
    INJ_ON func domain -> binary "func" func "domain" domain
    INJ_ON2 func domain1 domain2 -> ternary "func" func "domain1" domain1 "domain2" domain2
    BIJ_ON func domain codomain -> ternary "func" func "domain" domain "codomain" codomain
    INF quasitype -> unary "quasitype" quasitype
    FIN quasitype -> unary "quasitype" quasitype
    COUNT quasitype -> unary "quasitype" quasitype
    -- Table 6.10 (Simple Type Theory)
    PiPC _ _ -> []
    Pi variable domain codomain -> ternary "variable" variable "domain" domain "codomain" codomain
    SigmaPC _ _ -> []
    Sigma variable domain codomain -> ternary "variable" variable "domain" domain "codomain" codomain
    -- Table 11.1 (Simple Type Theory)
    SequencesPC _ -> []
    SeqQTy _ -> []
    StreamsPC _ -> []
    SeqInfQTy _ -> []
    ListsPC _ -> []
    SeqFinQTy _ -> []
    ConsPC _ -> []
    Cons headExpr tailExpr -> binary "head" headExpr "tail" tailExpr
    HeadPC _ -> []
    TailPC _ -> []
    NilPC _ -> []
    List children -> indexed children
    LenPC _ -> []
    Len child -> unary "expr" child
    AppendPC _ -> []
    NlistsPC _ -> []
    SeqNFinQTy _ lengthExpr -> unary "length" lengthExpr
    -- Table 13.1 (Simple Type Theory)
    Minus child -> unary "expr" child
    Recip child -> unary "expr" child
    Frac numerator denominator -> binary "numerator" numerator "denominator" denominator
    Abs child -> unary "expr" child
    Sqrt child -> unary "expr" child
    Norm child -> unary "expr" child
    Sum variable lower upper body -> [(sub "variable", variable), (sub "lower", lower), (sub "upper", upper), (sub "body", body)]
    Prod variable lower upper body -> [(sub "variable", variable), (sub "lower", lower), (sub "upper", upper), (sub "body", body)]
    Lim variable at body -> ternary "variable" variable "at" at "body" body
    RightLim variable at body -> ternary "variable" variable "at" at "body" body
    LeftLim variable at body -> ternary "variable" variable "at" at "body" body
    LimSeq variable body -> binary "variable" variable "body" body
    Integral lower upper body variable -> [(sub "lower", lower), (sub "upper", upper), (sub "body", body), (sub "variable", variable)]
    -- Table 9 (Monoid Theory in Alonzo)
    SetOpPC _ _ _ -> []
    FunCompPairPC _ _ _ -> []
    FunCompPair f g -> binary "f" f "g" g
    FunAppPairPC _ _ -> []
    -- Table 10 (Monoid Theory in Alonzo)
    MONOID carrier operation identity -> ternary "carrier" carrier "operation" operation "identity" identity
    COM_MONOID carrier operation identity -> ternary "carrier" carrier "operation" operation "identity" identity
    MON_ACTION monoidCarrier actedCarrier monoidOperation identity action ->
      [ (sub "monoidCarrier", monoidCarrier),
        (sub "actedCarrier", actedCarrier),
        (sub "monoidOperation", monoidOperation),
        (sub "identity", identity),
        (sub "action", action)
      ]
    MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism ->
      [ (sub "sourceCarrier", sourceCarrier),
        (sub "targetCarrier", targetCarrier),
        (sub "sourceOperation", sourceOperation),
        (sub "sourceIdentity", sourceIdentity),
        (sub "targetOperation", targetOperation),
        (sub "targetIdentity", targetIdentity),
        (sub "homomorphism", homomorphism)
      ]
    -- Table 13 (Monoid Theory in Alonzo)
    CatApp left right -> binary "left" left "right" right
    SetCatApp left right -> binary "left" left "right" right
    IterCat variable lower upper body ->
      [(sub "variable", variable), (sub "lower", lower), (sub "upper", upper), (sub "body", body)]
  where
    sub name = path ++ "." ++ name
    unary name child = [(sub name, child)]
    binary name1 child1 name2 child2 = [(sub name1, child1), (sub name2, child2)]
    ternary name1 child1 name2 child2 name3 child3 = [(sub name1, child1), (sub name2, child2), (sub name3, child3)]
    indexed = indexedFrom 0
    indexedFrom _ [] = []
    indexedFrom index (child : children) = (sub ("item" ++ show index), child) : indexedFrom (index + 1) children

typeCheckCompactUntracked :: Expr -> TypeCheckResult
typeCheckCompactUntracked (AliasRef name) =
  typeError ("Unresolved alias reference: " ++ name)
typeCheckCompactUntracked (Var _ t) =
  Right t
typeCheckCompactUntracked (Con _ t) =
  Right t
typeCheckCompactUntracked (Eq e1 e2) =
  sameTypeResultE "Types must be the same in an equality" BoolTy e1 e2
typeCheckCompactUntracked (FunApp fun exp) =
  typeCheck2 fun exp $ \funTy argTy ->
    case functionType funTy of
      Just (a, b) ->
        if a == argTy
          then Right b
          else typeMismatch "Function applied to an argument of the wrong type" a argTy
      Nothing ->
        gotType "First expression in function application must be of function type" funTy
typeCheckCompactUntracked (FunAbs v exp) =
  case requireVarResult "First expression in function abstraction must be a variable" v of
    Left err -> Left err
    Right varTy ->
      case typeCheckCompactUntracked exp of
        Left err -> Left err
        Right bodyTy -> Right (FunTy varTy bodyTy)
typeCheckCompactUntracked (DefDes v exp) =
  case requireVarResult "First argument of definite description must be a variable" v of
    Left err -> Left err
    Right varTy ->
      case typeCheckCompactUntracked exp of
        Left err -> Left err
        Right bodyTy ->
          if bodyTy == BoolTy
            then
              if varTy == BoolTy
                then Left "Variable in definite description must not be of type BoolTy"
                else Right varTy
            else gotType "Second expression in definite description must be of type BoolTy" bodyTy
typeCheckCompactUntracked (OrdPair e1 e2) =
  typeCheck2 e1 e2 $ \t1 t2 -> Right (ProdTy t1 t2)
typeCheckCompactUntracked TruePC =
  Right BoolTy
typeCheckCompactUntracked FalsePC =
  Right BoolTy
typeCheckCompactUntracked AndPC =
  Right (FunTy BoolTy (FunTy BoolTy BoolTy))
typeCheckCompactUntracked (And e1 e2) =
  boolBinaryResult "both expressions in conjunction must be of type BoolTy" e1 e2
typeCheckCompactUntracked ImplPC =
  Right (FunTy BoolTy (FunTy BoolTy BoolTy))
typeCheckCompactUntracked (Impl e1 e2) =
  boolBinaryResult "both expressions in implication must be of type BoolTy" e1 e2
typeCheckCompactUntracked NegPC =
  Right (FunTy BoolTy BoolTy)
typeCheckCompactUntracked (Neg e) =
  boolUnaryResult "expression in negation must be of type BoolTy" e
typeCheckCompactUntracked OrPC =
  Right (FunTy BoolTy (FunTy BoolTy BoolTy))
typeCheckCompactUntracked (Or e1 e2) =
  boolBinaryResult "both expressions in disjunction must be of type BoolTy" e1 e2
typeCheckCompactUntracked (Bin e1 op e2) =
  typeCheck3 e1 op e2 $ \t1 opTy t2 ->
    if t1 == t2
      then case binOpResultType t1 opTy of
        Just z -> Right z
        Nothing -> gotType ("operator cannot combine two operands of type " ++ prettyType t1) opTy
      else sidesMismatch "types of operands must match" t1 t2
typeCheckCompactUntracked (Iff e1 e2) =
  boolBinaryResult "both expressions in iff must be of type BoolTy" e1 e2
typeCheckCompactUntracked (NEq e1 e2) =
  sameTypeResultE "expressions in quasi-inequality must have same type" BoolTy e1 e2
typeCheckCompactUntracked (LE e1 e2) =
  sameTypeResultE "expressions being compared must have same type" BoolTy e1 e2
typeCheckCompactUntracked (GE e1 e2) =
  sameTypeResultE "expressions being compared must have same type" BoolTy e1 e2
typeCheckCompactUntracked (LT e1 e2) =
  sameTypeResultE "expressions being compared must have same type" BoolTy e1 e2
typeCheckCompactUntracked (GT e1 e2) =
  sameTypeResultE "expressions being compared must have same type" BoolTy e1 e2
typeCheckCompactUntracked (Eq2 e1 e2 e3) =
  typeCheck3 e1 e2 e3 $ \t1 t2 t3 ->
    if t1 == t2 && t2 == t3
      then Right BoolTy
      else
        if t1 == t2
          then typeMismatch "all the expressions being compared must be of same type" t2 t3
          else typeMismatch "all the expressions being compared must be of same type" t1 t2
typeCheckCompactUntracked (Bin2 e1 op1 e2 op2 e3) =
  typeCheck5 e1 op1 e2 op2 e3 $ \t1 op1Ty t2 op2Ty t3 ->
    if t1 == t2 && t2 == t3
      then
        if boolBinOpForTypeResult t1 op1Ty && boolBinOpForTypeResult t2 op2Ty
          then Right BoolTy
          else Left "operator type mismatch"
      else Left "types of all 3 operands must match"
typeCheckCompactUntracked (Forall v exp) =
  quantifiedBoolResult
    "forall quantifier must have a variable first"
    "second expression in forall must be of type BoolTy"
    v
    exp
typeCheckCompactUntracked (Forsome v exp) =
  quantifiedBoolResult
    "existential quantifier must have a variable first"
    "second expression in existential quantifier must be of type BoolTy"
    v
    exp
typeCheckCompactUntracked (ForsomeU v exp) =
  quantifiedBoolResult
    "unique existential quantifier must have a variable first"
    "second expression in unique existential quantifier must be of type BoolTy"
    v
    exp
typeCheckCompactUntracked (BotPC t) =
  Right t
typeCheckCompactUntracked (EmpFunPC t1 t2) =
  if t2 == BoolTy
    then Left "second type must not be BoolTy"
    else Right (FunTy t1 t2)
typeCheckCompactUntracked (IsDef e) =
  boolIfChildCorrectResult e
typeCheckCompactUntracked (IsUndef e) =
  boolIfChildCorrectResult e
typeCheckCompactUntracked (QEq e1 e2) =
  sameTypeResultE "expressions in quasi-equality must have same type" BoolTy e1 e2
typeCheckCompactUntracked (NQEq e1 e2) =
  sameTypeResultE "expressions in quasi-inequality must have same type" BoolTy e1 e2
typeCheckCompactUntracked (If cond e1 e2) =
  typeCheck3 cond e1 e2 $ \condTy t1 t2 ->
    if condTy == BoolTy
      then
        if t1 == t2
          then Right t1
          else typeMismatch "types of second and third arguments in If constructor must match" t1 t2
      else typeMismatch "type of first argument of If constructor must be BoolTy" BoolTy condTy
typeCheckCompactUntracked (In e set) =
  elementResultE e set
typeCheckCompactUntracked (NIn e set) =
  elementResultE e set
typeCheckCompactUntracked (Set v exp) =
  case requireVarResult "set comprehension must take in a variable first" v of
    Left err -> Left err
    Right varTy ->
      case typeCheckCompactUntracked exp of
        Left err -> Left err
        Right bodyTy ->
          if bodyTy == BoolTy
            then Right (setTy varTy)
            else gotType "set comprehension must take in a boolean expression second" bodyTy
typeCheckCompactUntracked (EmpSetPC t) =
  Right (setTy t)
typeCheckCompactUntracked (EmpSetAltPC t) =
  Right (setTy t)
typeCheckCompactUntracked (UnivSetPC t) =
  Right (setTy t)
typeCheckCompactUntracked (FinSetPC n t) =
  finiteSetTypeResult n t
typeCheckCompactUntracked (FinSet es) =
  finiteSetLitTypeResult es
typeCheckCompactUntracked (SubseteqPC t) =
  let setT = setTy t
   in Right (FunTy setT (FunTy setT BoolTy))
typeCheckCompactUntracked (SubsetLE e1 e2) =
  subsetComparisonResultE e1 e2
typeCheckCompactUntracked (SubsetGE e1 e2) =
  subsetComparisonResultE e1 e2
typeCheckCompactUntracked (SubsetLT e1 e2) =
  subsetComparisonResultE e1 e2
typeCheckCompactUntracked (SubsetGT e1 e2) =
  subsetComparisonResultE e1 e2
typeCheckCompactUntracked (UnionPC t) =
  Right (FunTy (setTy t) (FunTy (setTy t) (setTy t)))
typeCheckCompactUntracked (IntersPC t) =
  Right (FunTy (setTy t) (FunTy (setTy t) (setTy t)))
typeCheckCompactUntracked (ComplPC t) =
  Right (FunTy (setTy t) (setTy t))
typeCheckCompactUntracked (Compl e) =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right ty ->
      case setElementTypeResult ty of
        Just elemTy -> Right (setTy elemTy)
        Nothing -> gotType "argument to complement must be a set" ty
typeCheckCompactUntracked (SetDiffPC t) =
  let setT = setTy t
   in Right (FunTy setT (FunTy setT setT))
-- Table 6.6 (Simple Type Theory)
typeCheckCompactUntracked (Tuple es) =
  tupleTypeResult es
typeCheckCompactUntracked (FstPC a b) =
  Right (FunTy (ProdTy a b) a)
typeCheckCompactUntracked (SndPC a b) =
  Right (FunTy (ProdTy a b) b)
-- Table 6.7 (Simple Type Theory)
typeCheckCompactUntracked (IdFunPC t) =
  Right (FunTy t t)
typeCheckCompactUntracked (DomPC a b) =
  Right (FunTy (FunTy a b) (setTy a))
typeCheckCompactUntracked (RanPC a b) =
  Right (FunTy (FunTy a b) (setTy b))
typeCheckCompactUntracked (SubfuneqPC a b) =
  let funTy = FunTy a b
   in Right (FunTy funTy (FunTy funTy BoolTy))
typeCheckCompactUntracked (SubfunLE f g) =
  subfunComparisonResultE f g
typeCheckCompactUntracked (SubfunGE f g) =
  subfunComparisonResultE f g
typeCheckCompactUntracked (SubfunLT f g) =
  subfunComparisonResultE f g
typeCheckCompactUntracked (SubfunGT f g) =
  subfunComparisonResultE f g
typeCheckCompactUntracked (FunCompPC t1 t2 t3) =
  Right (FunTy (FunTy t1 t2) (FunTy (FunTy t2 t3) (FunTy t1 t3)))
typeCheckCompactUntracked (FunComp f1 f2) =
  typeCheck2 f1 f2 $ \f1Ty f2Ty ->
    case (functionType f1Ty, functionType f2Ty) of
      (Just (t1, t2), Just (t3, t4)) ->
        if t2 == t3
          then Right (FunTy t1 t4)
          else typeMismatch "function types not matching in function composition" t2 t3
      _ ->
        Left "both arguments to function composition must be functions"
typeCheckCompactUntracked (RestrictPC a b) =
  let funTy = FunTy a b
   in Right (FunTy funTy (FunTy (setTy a) funTy))
typeCheckCompactUntracked (Restrict f s) =
  typeCheck2 f s $ \fTy sTy ->
    case functionType fTy of
      Just (t1, _) ->
        if sTy == setTy t1
          then Right fTy
          else typeMismatch "second argument to restriction must be a set of the correct type" (setTy t1) sTy
      Nothing ->
        gotType "first argument to restriction must be a function" fTy
-- Table 6.8 (Simple Type Theory)
typeCheckCompactUntracked (TOTAL f) =
  unaryFunctionPredicateResult "argument in TOTAL constructor must be of type FunTy" f
typeCheckCompactUntracked (TOTAL2 f) =
  binaryFunctionPredicateResult "argument in TOTAL2 constructor must be a function with 2 arguments" f
typeCheckCompactUntracked (SURJ f) =
  unaryFunctionPredicateResult "argument in SURJ constructor must be of type FunTy" f
typeCheckCompactUntracked (SURJ2 f) =
  binaryFunctionPredicateResult "argument in SURJ2 constructor must be a function with 2 arguments" f
typeCheckCompactUntracked (INJ f) =
  unaryFunctionPredicateResult "argument in INJ constructor must be of type FunTy" f
typeCheckCompactUntracked (INJ2 f) =
  binaryFunctionPredicateResult "argument in INJ2 constructor must be a function with 2 arguments" f
typeCheckCompactUntracked (BIJ f) =
  unaryFunctionPredicateResult "argument in BIJ constructor must be of type FunTy" f
typeCheckCompactUntracked (DISTINCT es) =
  distinctResultE es
-- Table 6.9 (Simple Type Theory)
typeCheckCompactUntracked (FunAbsQTy v q body) =
  qFunAbsResult v q body
typeCheckCompactUntracked (ForallQTy v q body) =
  qQuantifiedBoolResult
    "first argument for quasitype forall must be a Var"
    "quasitype forall must have matching variable and quasitype types"
    "expression in quasitype forall must be of type BoolTy"
    v
    q
    body
typeCheckCompactUntracked (ForsomeQTy v q body) =
  qQuantifiedBoolResult
    "first argument for quasitype existential quantifier must be a Var"
    "quasitype existential quantifier must have matching variable and quasitype types"
    "expression in quasitype existential quantifier must be of type BoolTy"
    v
    q
    body
typeCheckCompactUntracked (DefDesQTy v q body) =
  qDefDesResult v q body
typeCheckCompactUntracked (IsDefInQTy e q) =
  qDefinedResultE "definedIn quasitype expression must have quasitype matching the expression type" e q
typeCheckCompactUntracked (IsUndefInQTy e q) =
  qDefinedResultE "undefinedIn quasitype expression must have quasitype matching the expression type" e q
typeCheckCompactUntracked (FunQTyPC t1 t2) =
  if t2 == BoolTy
    then Left "second type in quasi function type constructor must not be BoolTy"
    else Right (FunTy (setTy t1) (FunTy (setTy t2) (setTy (FunTy t1 t2))))
typeCheckCompactUntracked (ProdQTyPC t1 t2) =
  Right (FunTy (setTy t1) (FunTy (setTy t2) (setTy (ProdTy t1 t2))))
typeCheckCompactUntracked (SetQTy q) =
  setQTyResult q
typeCheckCompactUntracked (FunQTyQQ q1 q2) =
  qFunTyResult "first expression in quasi function type must be a set" "second expression in quasi function type must be a set" q1 q2
typeCheckCompactUntracked (FunQTyTQ t1 q2) =
  qUFunTyResult "second expression in quasi function type must be a set" t1 q2
typeCheckCompactUntracked (FunQTyQT q1 t2) =
  qFunTyUResult "first expression in quasi function type must be a set" q1 t2
typeCheckCompactUntracked (ProdQTyQQ q1 q2) =
  qProdTyResult "first expression in quasi product type must be a set" "second expression in quasi product type must be a set" q1 q2
typeCheckCompactUntracked (ProdQTyTQ t1 q2) =
  qUProdTyResult "second expression in quasi product type must be a set" t1 q2
typeCheckCompactUntracked (ProdQTyQT q1 t2) =
  qProdTyUResult "first expression in quasi product type must be a set" q1 t2
typeCheckCompactUntracked (TOTAL_ON f q r) =
  qFunctionPredicateResult
    "first argument to TOTAL_ON must be a function"
    "domain for quasitype TOTAL-ON must be a set of the same type as the function input"
    "range for quasitype TOTAL-ON must be a set of the same type as the function output"
    f
    q
    r
typeCheckCompactUntracked (TOTAL_ON2 f q r s) =
  qBinaryFunctionPredicateResult
    "first argument to quasitype TOTAL-ON2 must be a 2 input function"
    "second argument to quasitype TOTAL-ON2 must be a set of the type of the first input to the function"
    "third argument to quasitype TOTAL-ON2 must be a set of the type of the second input to the function"
    "fourth argument to quasitype TOTAL-ON2 must be a set of the return type of the function"
    f
    q
    r
    s
typeCheckCompactUntracked (SURJ_ON f q r) =
  qFunctionPredicateResult
    "first argument to SURJ_ON must be a function"
    "domain for quasitype SURJ-ON must be a set of the same type as the function input"
    "range for quasitype SURJ-ON must be a set of the same type as the function output"
    f
    q
    r
typeCheckCompactUntracked (SURJ_ON2 f q r s) =
  qBinaryFunctionPredicateResult
    "first argument to quasitype SURJ-ON2 must be a 2 input function"
    "second argument to quasitype SURJ-ON2 must be a set of the type of the first input to the function"
    "third argument to quasitype SURJ-ON2 must be a set of the type of the second input to the function"
    "fourth argument to quasitype SURJ-ON2 must be a set of the return type of the function"
    f
    q
    r
    s
typeCheckCompactUntracked (INJ_ON f q) =
  typeCheck2 f q $ \fTy qTy ->
    case functionType fTy of
      Just (t1, _) ->
        if qTy == setTy t1
          then Right BoolTy
          else typeMismatch "domain for quasitype INJ-ON must be a set of the same type as the function input" (setTy t1) qTy
      Nothing ->
        gotType "first argument to quasitype INJ-ON must be a function" fTy
typeCheckCompactUntracked (INJ_ON2 f q r) =
  typeCheck3 f q r $ \fTy qTy rTy ->
    case binaryFunctionType fTy of
      Just (t1, t2, _) ->
        if qTy == setTy t1 && rTy == setTy t2
          then Right BoolTy
          else
            if qTy == setTy t1
              then typeMismatch "quasitypes must match the two input types of the function" (setTy t2) rTy
              else typeMismatch "quasitypes must match the two input types of the function" (setTy t1) qTy
      Nothing ->
        gotType "first argument to INJ-ON2 must be a binary function" fTy
typeCheckCompactUntracked (BIJ_ON f q r) =
  qFunctionPredicateResult
    "first argument to BIJ_ON must be a function"
    "domain for quasitype BIJ-ON must be a set of the same type as the function input"
    "range for quasitype BIJ-ON must be a set of the same type as the function output"
    f
    q
    r
typeCheckCompactUntracked (INF q) =
  setPredicateResult "argument for quasitype INF must of a set type" q
typeCheckCompactUntracked (FIN q) =
  setPredicateResult "argument for quasitype FIN must be of a set type" q
typeCheckCompactUntracked (COUNT q) =
  setPredicateResult "argument for quasitype COUNT must be of a set type" q
-- Table 6.10 (Simple Type Theory)
typeCheckCompactUntracked (PiPC t1 t2) =
  if t2 == BoolTy
    then Left "second type in PiPC must not be BoolTy"
    else Right (FunTy (setTy t1) (FunTy (FunTy t1 (setTy t2)) (setTy (FunTy t1 t2))))
typeCheckCompactUntracked (Pi v q r) =
  piResult v q r
typeCheckCompactUntracked (SigmaPC t1 t2) =
  Right (FunTy (setTy t1) (FunTy (FunTy t1 (setTy t2)) (setTy (ProdTy t1 t2))))
typeCheckCompactUntracked (Sigma v q r) =
  sigmaResult v q r
-- Table 11.1 (Simple Type Theory)
typeCheckCompactUntracked (SequencesPC beta) =
  sequenceSetResult beta
typeCheckCompactUntracked (SeqQTy beta) =
  sequenceSetResult beta
typeCheckCompactUntracked (StreamsPC beta) =
  sequenceSetResult beta
typeCheckCompactUntracked (SeqInfQTy beta) =
  sequenceSetResult beta
typeCheckCompactUntracked (ListsPC beta) =
  partialSequenceSetResult "ListsPC" beta
typeCheckCompactUntracked (SeqFinQTy beta) =
  partialSequenceSetResult "SeqFinQTy" beta
typeCheckCompactUntracked (ConsPC beta) =
  let sequenceTy = FunTy sequenceIndexType beta
   in Right (FunTy beta (FunTy sequenceTy sequenceTy))
typeCheckCompactUntracked (Cons headExpr tailExpr) =
  typeCheck2 headExpr tailExpr $ \headTy tailTy ->
    case functionType tailTy of
      Nothing -> gotType "tail argument to Cons must be a sequence" tailTy
      Just (alpha, beta) ->
        case sequenceIndexResult "Cons" alpha of
          Left err -> Left err
          Right _ ->
            if headTy == beta
              then Right tailTy
              else typeMismatch "head argument to Cons must match the sequence element type" beta headTy
typeCheckCompactUntracked (HeadPC beta) =
  case partialSequenceTypesResult "HeadPC" beta of
    Left err -> Left err
    Right sequenceTy -> Right (FunTy sequenceTy beta)
typeCheckCompactUntracked (TailPC beta) =
  let sequenceTy = FunTy sequenceIndexType beta
   in Right (FunTy sequenceTy sequenceTy)
typeCheckCompactUntracked (NilPC beta) =
  partialSequenceTypesResult "NilPC" beta
typeCheckCompactUntracked (List elements) =
  sequenceListResult elements
typeCheckCompactUntracked (LenPC beta) =
  case partialSequenceTypesResult "LenPC" beta of
    Left err -> Left err
    Right sequenceTy -> Right (FunTy sequenceTy sequenceIndexType)
typeCheckCompactUntracked (Len sequence) =
  case typeCheckCompactUntracked sequence of
    Left err -> Left err
    Right sequenceTy ->
      case functionType sequenceTy of
        Nothing -> gotType "argument to Len must be a sequence" sequenceTy
        Just (alpha, beta) ->
          case sequenceIndexResult "Len" alpha of
            Left err -> Left err
            Right _ ->
              case partialSequenceTypesResult "Len" beta of
                Left err -> Left err
                Right _ -> Right alpha
typeCheckCompactUntracked (AppendPC beta) =
  case partialSequenceTypesResult "AppendPC" beta of
    Left err -> Left err
    Right sequenceTy -> Right (FunTy sequenceTy (FunTy sequenceTy sequenceTy))
typeCheckCompactUntracked (NlistsPC beta) =
  case partialSequenceTypesResult "NlistsPC" beta of
    Left err -> Left err
    Right sequenceTy -> Right (FunTy sequenceIndexType (setTy sequenceTy))
typeCheckCompactUntracked (SeqNFinQTy beta lengthExpr) =
  case typeCheckCompactUntracked lengthExpr of
    Left err -> Left err
    Right alpha ->
      case sequenceIndexResult "SeqNFinQTy" alpha of
        Left err -> Left err
        Right _ ->
          case partialSequenceTypesResult "SeqNFinQTy" beta of
            Left err -> Left err
            Right sequenceTy -> Right (setTy sequenceTy)
-- Table 13.1 (Simple Type Theory)
typeCheckCompactUntracked (Minus expr) =
  realUnaryResult "argument to Minus must have type R" expr
typeCheckCompactUntracked (Recip expr) =
  realUnaryResult "argument to Recip must have type R" expr
typeCheckCompactUntracked (Frac numerator denominator) =
  realBinaryResult "arguments to Frac must have type R" numerator denominator
typeCheckCompactUntracked (Abs expr) =
  realUnaryResult "argument to Abs must have type R" expr
typeCheckCompactUntracked (Sqrt expr) =
  realUnaryResult "argument to Sqrt must have type R" expr
typeCheckCompactUntracked (Norm expr) =
  case typeCheckCompactUntracked expr of
    Left err -> Left err
    Right actual ->
      let expected = FunTy realType realType
       in if actual == expected
            then Right realType
            else typeMismatch "argument to Norm must be a function from R to R" expected actual
typeCheckCompactUntracked (Sum variable lower upper body) =
  realBinderResult "Sum" True variable lower upper body
typeCheckCompactUntracked (Prod variable lower upper body) =
  realBinderResult "Prod" True variable lower upper body
typeCheckCompactUntracked (Lim variable at body) =
  realLimitResult "Lim" variable at body
typeCheckCompactUntracked (RightLim variable at body) =
  realLimitResult "RightLim" variable at body
typeCheckCompactUntracked (LeftLim variable at body) =
  realLimitResult "LeftLim" variable at body
typeCheckCompactUntracked (LimSeq variable body) =
  case requireRealVariable "LimSeq" variable of
    Left err -> Left err
    Right _ -> realUnaryResult "body of LimSeq must have type R" body
typeCheckCompactUntracked (Integral lower upper body variable) =
  case requireRealVariable "Integral" variable of
    Left err -> Left err
    Right _ ->
      typeCheck3 lower upper body $ \lowerTy upperTy bodyTy ->
        firstRealMismatch "bounds and body of Integral must have type R" [lowerTy, upperTy, bodyTy]
-- Table 9 (Monoid Theory in Alonzo)
typeCheckCompactUntracked (SetOpPC alpha beta gamma) =
  let operationTy = FunTy (ProdTy alpha beta) gamma
      setPairTy = ProdTy (setTy alpha) (setTy beta)
   in Right (FunTy operationTy (FunTy setPairTy (setTy gamma)))
typeCheckCompactUntracked (FunCompPairPC alpha beta gamma) =
  let pairTy = ProdTy (FunTy alpha beta) (FunTy beta gamma)
   in Right (FunTy pairTy (FunTy alpha gamma))
typeCheckCompactUntracked (FunCompPair f g) =
  typeCheck2 f g $ \fTy gTy ->
    case (functionType fTy, functionType gTy) of
      (Just (alpha, beta), Just (beta', gamma)) ->
        if beta == beta'
          then Right (FunTy alpha gamma)
          else typeMismatch "function types not matching in pair-based function composition" beta beta'
      _ ->
        typeError "both arguments to pair-based function composition must be functions"
typeCheckCompactUntracked (FunAppPairPC alpha beta) =
  Right (FunTy (ProdTy (FunTy alpha beta) alpha) beta)
-- Table 10 (Monoid Theory in Alonzo)
typeCheckCompactUntracked (MONOID carrier operation identity) =
  typeCheck3 carrier operation identity $ \carrierTy operationTy identityTy ->
    case monoidElementTypeFromTypes "MONOID" carrierTy operationTy identityTy of
      Left err -> Left err
      Right _ -> Right BoolTy
typeCheckCompactUntracked (COM_MONOID carrier operation identity) =
  typeCheck3 carrier operation identity $ \carrierTy operationTy identityTy ->
    case monoidElementTypeFromTypes "COM_MONOID" carrierTy operationTy identityTy of
      Left err -> Left err
      Right _ -> Right BoolTy
typeCheckCompactUntracked (MON_ACTION monoidCarrier actedCarrier monoidOperation identity action) =
  typeCheck5 monoidCarrier actedCarrier monoidOperation identity action $ \monoidCarrierTy actedCarrierTy monoidOperationTy identityTy actionTy ->
    case monoidElementTypeFromTypes "MON_ACTION" monoidCarrierTy monoidOperationTy identityTy of
      Left err -> Left err
      Right alpha ->
        case setElementTypeResult actedCarrierTy of
          Nothing -> gotType "second argument to MON_ACTION must be a set" actedCarrierTy
          Just beta ->
            let expectedActionTy = FunTy (ProdTy alpha beta) beta
             in if actionTy == expectedActionTy
                  then Right BoolTy
                  else typeMismatch "action in MON_ACTION has the wrong type" expectedActionTy actionTy
typeCheckCompactUntracked (MON_HOMOM sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism) =
  typeCheck7 sourceCarrier targetCarrier sourceOperation sourceIdentity targetOperation targetIdentity homomorphism $ \sourceCarrierTy targetCarrierTy sourceOperationTy sourceIdentityTy targetOperationTy targetIdentityTy homomorphismTy ->
    case monoidElementTypeFromTypes "source MON_HOMOM" sourceCarrierTy sourceOperationTy sourceIdentityTy of
      Left err -> Left err
      Right alpha ->
        case monoidElementTypeFromTypes "target MON_HOMOM" targetCarrierTy targetOperationTy targetIdentityTy of
          Left err -> Left err
          Right beta ->
            let expectedHomomorphismTy = FunTy alpha beta
             in if homomorphismTy == expectedHomomorphismTy
                  then Right BoolTy
                  else typeMismatch "homomorphism in MON_HOMOM has the wrong type" expectedHomomorphismTy homomorphismTy
-- Table 13 (Monoid Theory in Alonzo)
typeCheckCompactUntracked (CatApp left right) =
  typeCheck2 left right $ \leftTy rightTy ->
    case (sequenceElementTypeFromType "left argument to CatApp" leftTy, sequenceElementTypeFromType "right argument to CatApp" rightTy) of
      (Left err, _) -> Left err
      (_, Left err) -> Left err
      (Right leftElementTy, Right rightElementTy) ->
        if leftElementTy == rightElementTy
          then Right leftTy
          else typeMismatch "CatApp sequences must have the same element type" leftElementTy rightElementTy
typeCheckCompactUntracked (SetCatApp left right) =
  typeCheck2 left right $ \leftTy rightTy ->
    case (sequenceSetElementTypeFromType "left argument to SetCatApp" leftTy, sequenceSetElementTypeFromType "right argument to SetCatApp" rightTy) of
      (Left err, _) -> Left err
      (_, Left err) -> Left err
      (Right leftElementTy, Right rightElementTy) ->
        if leftElementTy == rightElementTy
          then Right leftTy
          else typeMismatch "SetCatApp sequence sets must have the same element type" leftElementTy rightElementTy
typeCheckCompactUntracked (IterCat variable lower upper body) =
  case requireRealVariable "IterCat" variable of
    Left err -> Left err
    Right _ ->
      typeCheck3 lower upper body $ \lowerTy upperTy bodyTy ->
        if lowerTy /= realType
          then typeMismatch "lower bound of IterCat must have type R" realType lowerTy
          else
            if upperTy /= realType
              then typeMismatch "upper bound of IterCat must have type R" realType upperTy
              else
                case sequenceElementTypeFromType "body of IterCat" bodyTy of
                  Left err -> Left err
                  Right _ -> Right bodyTy

typeCheck2 :: Expr -> Expr -> (Type -> Type -> TypeCheckResult) -> TypeCheckResult
typeCheck2 e1 e2 f =
  case typeCheckCompactUntracked e1 of
    Left err -> Left err
    Right t1 ->
      case typeCheckCompactUntracked e2 of
        Left err -> Left err
        Right t2 -> f t1 t2

typeCheck3 :: Expr -> Expr -> Expr -> (Type -> Type -> Type -> TypeCheckResult) -> TypeCheckResult
typeCheck3 e1 e2 e3 f =
  case typeCheckCompactUntracked e1 of
    Left err -> Left err
    Right t1 ->
      case typeCheckCompactUntracked e2 of
        Left err -> Left err
        Right t2 ->
          case typeCheckCompactUntracked e3 of
            Left err -> Left err
            Right t3 -> f t1 t2 t3

typeCheck4 :: Expr -> Expr -> Expr -> Expr -> (Type -> Type -> Type -> Type -> TypeCheckResult) -> TypeCheckResult
typeCheck4 e1 e2 e3 e4 f =
  case typeCheckCompactUntracked e1 of
    Left err -> Left err
    Right t1 ->
      case typeCheckCompactUntracked e2 of
        Left err -> Left err
        Right t2 ->
          case typeCheckCompactUntracked e3 of
            Left err -> Left err
            Right t3 ->
              case typeCheckCompactUntracked e4 of
                Left err -> Left err
                Right t4 -> f t1 t2 t3 t4

typeCheck5 :: Expr -> Expr -> Expr -> Expr -> Expr -> (Type -> Type -> Type -> Type -> Type -> TypeCheckResult) -> TypeCheckResult
typeCheck5 e1 e2 e3 e4 e5 f =
  case typeCheckCompactUntracked e1 of
    Left err -> Left err
    Right t1 ->
      case typeCheckCompactUntracked e2 of
        Left err -> Left err
        Right t2 ->
          case typeCheckCompactUntracked e3 of
            Left err -> Left err
            Right t3 ->
              case typeCheckCompactUntracked e4 of
                Left err -> Left err
                Right t4 ->
                  case typeCheckCompactUntracked e5 of
                    Left err -> Left err
                    Right t5 -> f t1 t2 t3 t4 t5

typeCheck7 :: Expr -> Expr -> Expr -> Expr -> Expr -> Expr -> Expr -> (Type -> Type -> Type -> Type -> Type -> Type -> Type -> TypeCheckResult) -> TypeCheckResult
typeCheck7 e1 e2 e3 e4 e5 e6 e7 f =
  case typeCheckCompactUntracked e1 of
    Left err -> Left err
    Right t1 ->
      case typeCheckCompactUntracked e2 of
        Left err -> Left err
        Right t2 ->
          case typeCheckCompactUntracked e3 of
            Left err -> Left err
            Right t3 ->
              case typeCheckCompactUntracked e4 of
                Left err -> Left err
                Right t4 ->
                  case typeCheckCompactUntracked e5 of
                    Left err -> Left err
                    Right t5 ->
                      case typeCheckCompactUntracked e6 of
                        Left err -> Left err
                        Right t6 ->
                          case typeCheckCompactUntracked e7 of
                            Left err -> Left err
                            Right t7 -> f t1 t2 t3 t4 t5 t6 t7

requireVarResult :: String -> Expr -> TypeCheckResult
requireVarResult message expr =
  case typeCheckCompactUntracked expr of
    Left err -> Left err
    Right _ ->
      case expr of
        Var _ t -> Right t
        _ -> typeError message

sameTypeResultE :: String -> Type -> Expr -> Expr -> TypeCheckResult
sameTypeResultE message resultTy e1 e2 =
  typeCheck2 e1 e2 $ \t1 t2 ->
    if t1 == t2
      then Right resultTy
      else sidesMismatch message t1 t2

boolUnaryResult :: String -> Expr -> TypeCheckResult
boolUnaryResult message e =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right t ->
      if t == BoolTy
        then Right BoolTy
        else typeMismatch message BoolTy t

boolBinaryResult :: String -> Expr -> Expr -> TypeCheckResult
boolBinaryResult message e1 e2 =
  typeCheck2 e1 e2 $ \t1 t2 ->
    if t1 == BoolTy && t2 == BoolTy
      then Right BoolTy
      else typeMismatch message BoolTy (if t1 == BoolTy then t2 else t1)

boolIfChildCorrectResult :: Expr -> TypeCheckResult
boolIfChildCorrectResult e =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right _ -> Right BoolTy

boolBinOpForTypeResult :: Type -> Type -> Bool
boolBinOpForTypeResult t opTy =
  case binOpResultType t opTy of
    Just resultTy -> resultTy == BoolTy
    Nothing -> False

quantifiedBoolResult :: String -> String -> Expr -> Expr -> TypeCheckResult
quantifiedBoolResult varMessage bodyMessage v exp =
  case requireVarResult varMessage v of
    Left err -> Left err
    Right _ ->
      case typeCheckCompactUntracked exp of
        Left err -> Left err
        Right bodyTy ->
          if bodyTy == BoolTy
            then Right BoolTy
            else typeMismatch bodyMessage BoolTy bodyTy

elementResultE :: Expr -> Expr -> TypeCheckResult
elementResultE e set =
  typeCheck2 e set $ \elemTy setTyResult ->
    if setTyResult == setTy elemTy
      then Right BoolTy
      else typeMismatch "expression and set have mismatched types" (setTy elemTy) setTyResult

subsetComparisonResultE :: Expr -> Expr -> TypeCheckResult
subsetComparisonResultE e1 e2 =
  typeCheck2 e1 e2 $ \t1 t2 ->
    if t1 == t2
      then case setElementTypeResult t1 of
        Just _ -> Right BoolTy
        Nothing -> gotType "expressions being compared must be sets" t1
      else sidesMismatch "sets being compared must have the same type" t1 t2

subfunComparisonResultE :: Expr -> Expr -> TypeCheckResult
subfunComparisonResultE f g =
  typeCheck2 f g $ \fTy gTy ->
    if fTy == gTy
      then case functionType fTy of
        Just _ -> Right BoolTy
        Nothing -> gotType "expressions being compared must be functions" fTy
      else sidesMismatch "functions being compared must have the same type" fTy gTy

finiteSetTypeResult :: Int -> Type -> TypeCheckResult
finiteSetTypeResult n t
  | n >= 1 = Right (go n)
  | otherwise = Left "enumerated set must have positive size"
  where
    go 0 = setTy t
    go k = FunTy t (go (k - 1))

finiteSetLitTypeResult :: [Expr] -> TypeCheckResult
finiteSetLitTypeResult [] =
  Left "enumerated set literal must have at least one expression"
finiteSetLitTypeResult (e : es) =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right t ->
      case allSameTypeResult "all expressions in enumerated set literal must have same type" t es of
        Left err -> Left err
        Right _ -> Right (setTy t)

tupleTypeResult :: [Expr] -> TypeCheckResult
tupleTypeResult [] =
  Left "tuple must have at least one element"
tupleTypeResult [e] =
  typeCheckCompactUntracked e
tupleTypeResult (e : es) =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right t ->
      case tupleTypeResult es of
        Left err -> Left err
        Right restTy -> Right (ProdTy t restTy)

unaryFunctionPredicateResult :: String -> Expr -> TypeCheckResult
unaryFunctionPredicateResult message f =
  case typeCheckCompactUntracked f of
    Left err -> Left err
    Right ty ->
      case functionType ty of
        Just _ -> Right BoolTy
        Nothing -> gotType message ty

binaryFunctionPredicateResult :: String -> Expr -> TypeCheckResult
binaryFunctionPredicateResult message f =
  case typeCheckCompactUntracked f of
    Left err -> Left err
    Right ty ->
      case binaryFunctionType ty of
        Just _ -> Right BoolTy
        Nothing -> gotType message ty

distinctResultE :: [Expr] -> TypeCheckResult
distinctResultE [] =
  Left "DISTINCT must have at least two expressions"
distinctResultE [e] =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right _ -> Left "DISTINCT must have at least two expressions"
distinctResultE (e : es) =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right t ->
      case allSameTypeResult "all expressions in DISTINCT must have same type" t es of
        Left err -> Left err
        Right _ -> Right BoolTy

allSameTypeResult :: String -> Type -> [Expr] -> TypeCheckResult
allSameTypeResult _ _ [] =
  Right BoolTy
allSameTypeResult message t (e : es) =
  case typeCheckCompactUntracked e of
    Left err -> Left err
    Right eTy ->
      if t == eTy
        then allSameTypeResult message t es
        else typeMismatch message t eTy

qFunAbsResult :: Expr -> Expr -> Expr -> TypeCheckResult
qFunAbsResult v q body =
  case requireVarResult "first argument for quasitype function abstraction must be a Var" v of
    Left err -> Left err
    Right varTy ->
      typeCheck2 q body $ \qTy bodyTy ->
        if qTy == setTy varTy
          then Right (FunTy varTy bodyTy)
          else typeMismatch "quasitype function abstraction must have matching variable and quasitype types" (setTy varTy) qTy

qQuantifiedBoolResult :: String -> String -> String -> Expr -> Expr -> Expr -> TypeCheckResult
qQuantifiedBoolResult varMessage qMessage bodyMessage v q body =
  case requireVarResult varMessage v of
    Left err -> Left err
    Right varTy ->
      typeCheck2 q body $ \qTy bodyTy ->
        if qTy == setTy varTy
          then
            if bodyTy == BoolTy
              then Right BoolTy
              else typeMismatch bodyMessage BoolTy bodyTy
          else typeMismatch qMessage (setTy varTy) qTy

qDefDesResult :: Expr -> Expr -> Expr -> TypeCheckResult
qDefDesResult v q body =
  case requireVarResult "first argument for quasitype definite description must be a Var" v of
    Left err -> Left err
    Right varTy ->
      typeCheck2 q body $ \qTy bodyTy ->
        if varTy == BoolTy
          then Left "variable in quasitype definite description must not be of type BoolTy"
          else
            if qTy == setTy varTy
              then
                if bodyTy == BoolTy
                  then Right varTy
                  else typeMismatch "expression in quasitype definite description must be of type BoolTy" BoolTy bodyTy
              else typeMismatch "quasitype definite description must have matching variable and quasitype types" (setTy varTy) qTy

qDefinedResultE :: String -> Expr -> Expr -> TypeCheckResult
qDefinedResultE message e q =
  typeCheck2 e q $ \eTy qTy ->
    if qTy == setTy eTy
      then Right BoolTy
      else typeMismatch message (setTy eTy) qTy

qFunTyResult :: String -> String -> Expr -> Expr -> TypeCheckResult
qFunTyResult firstMessage secondMessage q1 q2 =
  typeCheck2 q1 q2 $ \q1Ty q2Ty ->
    case (setElementTypeResult q1Ty, setElementTypeResult q2Ty) of
      (Just t1, Just t2) ->
        if t2 == BoolTy
          then Right (setTy (setTy t1))
          else Right (setTy (FunTy t1 t2))
      (Nothing, _) -> gotType firstMessage q1Ty
      (_, Nothing) -> gotType secondMessage q2Ty

setQTyResult :: Expr -> TypeCheckResult
setQTyResult q =
  case typeCheckCompactUntracked q of
    Left err -> Left err
    Right qTy ->
      case setElementTypeResult qTy of
        Just t -> Right (setTy (setTy t))
        Nothing -> gotType "argument in set quasitype must be a set" qTy

qUFunTyResult :: String -> Type -> Expr -> TypeCheckResult
qUFunTyResult message t1 q2 =
  case typeCheckCompactUntracked q2 of
    Left err -> Left err
    Right q2Ty ->
      case setElementTypeResult q2Ty of
        Just t2 ->
          if t2 == BoolTy
            then Right (setTy (setTy t1))
            else Right (setTy (FunTy t1 t2))
        Nothing -> gotType message q2Ty

qFunTyUResult :: String -> Expr -> Type -> TypeCheckResult
qFunTyUResult message q1 t2 =
  case typeCheckCompactUntracked q1 of
    Left err -> Left err
    Right q1Ty ->
      case setElementTypeResult q1Ty of
        Just t1 ->
          if t2 == BoolTy
            then Right (setTy (setTy t1))
            else Right (setTy (FunTy t1 t2))
        Nothing -> gotType message q1Ty

qProdTyResult :: String -> String -> Expr -> Expr -> TypeCheckResult
qProdTyResult firstMessage secondMessage q1 q2 =
  typeCheck2 q1 q2 $ \q1Ty q2Ty ->
    case (setElementTypeResult q1Ty, setElementTypeResult q2Ty) of
      (Just t1, Just t2) -> Right (setTy (ProdTy t1 t2))
      (Nothing, _) -> gotType firstMessage q1Ty
      (_, Nothing) -> gotType secondMessage q2Ty

qUProdTyResult :: String -> Type -> Expr -> TypeCheckResult
qUProdTyResult message t1 q2 =
  case typeCheckCompactUntracked q2 of
    Left err -> Left err
    Right q2Ty ->
      case setElementTypeResult q2Ty of
        Just t2 -> Right (setTy (ProdTy t1 t2))
        Nothing -> gotType message q2Ty

qProdTyUResult :: String -> Expr -> Type -> TypeCheckResult
qProdTyUResult message q1 t2 =
  case typeCheckCompactUntracked q1 of
    Left err -> Left err
    Right q1Ty ->
      case setElementTypeResult q1Ty of
        Just t1 -> Right (setTy (ProdTy t1 t2))
        Nothing -> gotType message q1Ty

qFunctionPredicateResult :: String -> String -> String -> Expr -> Expr -> Expr -> TypeCheckResult
qFunctionPredicateResult firstMessage domainMessage rangeMessage f q r =
  typeCheck3 f q r $ \fTy qTy rTy ->
    case functionType fTy of
      Just (t1, t2) ->
        if qTy == setTy t1
          then
            if rTy == setTy t2
              then Right BoolTy
              else typeMismatch rangeMessage (setTy t2) rTy
          else typeMismatch domainMessage (setTy t1) qTy
      Nothing -> gotType firstMessage fTy

qBinaryFunctionPredicateResult :: String -> String -> String -> String -> Expr -> Expr -> Expr -> Expr -> TypeCheckResult
qBinaryFunctionPredicateResult firstMessage secondMessage thirdMessage fourthMessage f q r s =
  typeCheck4 f q r s $ \fTy qTy rTy sTy ->
    case binaryFunctionType fTy of
      Just (t1, t2, t3) ->
        if qTy == setTy t1
          then
            if rTy == setTy t2
              then
                if sTy == setTy t3
                  then Right BoolTy
                  else typeMismatch fourthMessage (setTy t3) sTy
              else typeMismatch thirdMessage (setTy t2) rTy
          else typeMismatch secondMessage (setTy t1) qTy
      Nothing -> gotType firstMessage fTy

setPredicateResult :: String -> Expr -> TypeCheckResult
setPredicateResult message q =
  case typeCheckCompactUntracked q of
    Left err -> Left err
    Right qTy ->
      case setElementTypeResult qTy of
        Just _ -> Right BoolTy
        Nothing -> gotType message qTy

piResult :: Expr -> Expr -> Expr -> TypeCheckResult
piResult v q r =
  case requireVarResult "first argument in Pi quasitype must be a variable" v of
    Left err -> Left err
    Right varTy ->
      typeCheck2 q r $ \qTy rTy ->
        if qTy == setTy varTy
          then case setElementTypeResult rTy of
            Just beta ->
              if beta == BoolTy
                then Left "body in Pi quasitype must be a set of non-BoolTy values"
                else Right (setTy (FunTy varTy beta))
            Nothing -> gotType "body in Pi quasitype must be a set" rTy
          else typeMismatch "Pi quasitype must have matching variable and domain quasitype types" (setTy varTy) qTy

sigmaResult :: Expr -> Expr -> Expr -> TypeCheckResult
sigmaResult v q r =
  case requireVarResult "first argument in Sigma quasitype must be a variable" v of
    Left err -> Left err
    Right varTy ->
      typeCheck2 q r $ \qTy rTy ->
        if qTy == setTy varTy
          then case setElementTypeResult rTy of
            Just beta -> Right (setTy (ProdTy varTy beta))
            Nothing -> gotType "body in Sigma quasitype must be a set" rTy
          else typeMismatch "Sigma quasitype must have matching variable and domain quasitype types" (setTy varTy) qTy

sequenceIndexResult :: String -> Type -> TypeCheckResult
sequenceIndexResult constructorName alpha =
  let expected = BaseTy "R"
   in if alpha == expected
        then Right alpha
        else typeMismatch (constructorName ++ " requires the COF natural-number carrier R as its index type") expected alpha

partialSequenceElementResult :: String -> Type -> TypeCheckResult
partialSequenceElementResult constructorName beta =
  if beta == BoolTy
    then typeError (constructorName ++ " requires a non-BoolTy element type because its definition uses partial values or definite description")
    else Right beta

partialSequenceTypesResult :: String -> Type -> TypeCheckResult
partialSequenceTypesResult constructorName beta =
  case partialSequenceElementResult constructorName beta of
    Left err -> Left err
    Right _ -> Right (FunTy sequenceIndexType beta)

sequenceSetResult :: Type -> TypeCheckResult
sequenceSetResult beta =
  Right (setTy (FunTy sequenceIndexType beta))

partialSequenceSetResult :: String -> Type -> TypeCheckResult
partialSequenceSetResult constructorName beta =
  case partialSequenceTypesResult constructorName beta of
    Left err -> Left err
    Right sequenceTy -> Right (setTy sequenceTy)

sequenceListResult :: [Expr] -> TypeCheckResult
sequenceListResult [] =
  typeError "List literal must have at least one element; use NilPC for the empty list"
sequenceListResult (element : elements) =
  case typeCheckCompactUntracked element of
    Left err -> Left err
    Right beta ->
      case partialSequenceElementResult "List" beta of
        Left err -> Left err
        Right _ ->
          case allSameTypeResult "all expressions in a List literal must have the same type" beta elements of
            Left err -> Left err
            Right _ -> Right (FunTy sequenceIndexType beta)

sequenceIndexType :: Type
sequenceIndexType = BaseTy "R"

realType :: Type
realType = BaseTy "R"

realUnaryResult :: String -> Expr -> TypeCheckResult
realUnaryResult message expr =
  case typeCheckCompactUntracked expr of
    Left err -> Left err
    Right actual ->
      if actual == realType
        then Right realType
        else typeMismatch message realType actual

realBinaryResult :: String -> Expr -> Expr -> TypeCheckResult
realBinaryResult message left right =
  typeCheck2 left right $ \leftTy rightTy -> firstRealMismatch message [leftTy, rightTy]

firstRealMismatch :: String -> [Type] -> TypeCheckResult
firstRealMismatch _ [] = Right realType
firstRealMismatch message (actual : rest) =
  if actual == realType
    then firstRealMismatch message rest
    else typeMismatch message realType actual

requireRealVariable :: String -> Expr -> TypeCheckResult
requireRealVariable constructorName variable =
  case requireVarResult ("variable in " ++ constructorName ++ " must be a Var") variable of
    Left err -> Left err
    Right actual ->
      if actual == realType
        then Right realType
        else typeMismatch ("variable in " ++ constructorName ++ " must have type R") realType actual

realBinderResult :: String -> Bool -> Expr -> Expr -> Expr -> Expr -> TypeCheckResult
realBinderResult constructorName requiresRealBody variable lower upper body =
  case requireRealVariable constructorName variable of
    Left err -> Left err
    Right _ ->
      typeCheck3 lower upper body $ \lowerTy upperTy bodyTy ->
        case firstRealMismatch ("bounds in " ++ constructorName ++ " must have type R") [lowerTy, upperTy] of
          Left err -> Left err
          Right _ ->
            if requiresRealBody && bodyTy /= realType
              then typeMismatch ("body of " ++ constructorName ++ " must have type R") realType bodyTy
              else Right bodyTy

realLimitResult :: String -> Expr -> Expr -> Expr -> TypeCheckResult
realLimitResult constructorName variable at body =
  case requireRealVariable constructorName variable of
    Left err -> Left err
    Right _ ->
      typeCheck2 at body $ \atTy bodyTy ->
        firstRealMismatch ("limit point and body of " ++ constructorName ++ " must have type R") [atTy, bodyTy]

monoidElementTypeFromTypes :: String -> Type -> Type -> Type -> TypeCheckResult
monoidElementTypeFromTypes constructorName carrierTy operationTy identityTy =
  case setElementTypeResult carrierTy of
    Nothing -> gotType ("carrier in " ++ constructorName ++ " must be a set") carrierTy
    Just alpha ->
      let expectedOperationTy = FunTy (ProdTy alpha alpha) alpha
       in if operationTy /= expectedOperationTy
            then typeMismatch ("operation in " ++ constructorName ++ " has the wrong type") expectedOperationTy operationTy
            else
              if identityTy /= alpha
                then typeMismatch ("identity in " ++ constructorName ++ " has the wrong type") alpha identityTy
                else Right alpha

sequenceElementTypeFromType :: String -> Type -> TypeCheckResult
sequenceElementTypeFromType description ty =
  case functionType ty of
    Nothing -> gotType (description ++ " must be a sequence of type R -> A") ty
    Just (indexTy, elementTy) ->
      if indexTy == sequenceIndexType
        then Right elementTy
        else typeMismatch (description ++ " must use R as its sequence index type") sequenceIndexType indexTy

sequenceSetElementTypeFromType :: String -> Type -> TypeCheckResult
sequenceSetElementTypeFromType description ty =
  case setElementTypeResult ty of
    Nothing -> gotType (description ++ " must be a set of sequences") ty
    Just sequenceTy -> sequenceElementTypeFromType description sequenceTy
