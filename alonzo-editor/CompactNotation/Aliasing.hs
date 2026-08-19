{-# LANGUAGE DeriveDataTypeable #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use record patterns" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Use if" #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Replace case with maybe" #-}

module CompactNotation.Aliasing where

import Prelude

import Data.Data (Data, cast, gmapM, gmapQ)
import Control.Monad (foldM)
import qualified Data.IntMap.Strict as IntMap
import Data.List (foldl', intercalate, nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import CompactNotation.Ast

type AliasEnvironment = [(String, Expr)]

directCompactChildren :: Expr -> [Expr]
directCompactChildren compact =
  concat (gmapQ directCompactChildrenFromData compact)

aliasRefsIn :: Expr -> [String]
aliasRefsIn compact =
  case compact of
    AliasRef name -> [name]
    _ -> concat (gmapQ aliasRefsInData compact)

mapCompactChildrenM :: (Expr -> Either String Expr) -> Expr -> Either String Expr
mapCompactChildrenM f compact =
  gmapM (mapCompactChildrenDataM f) compact

directCompactChildrenFromData :: (Data a) => a -> [Expr]
directCompactChildrenFromData value =
  case cast value of
    Just compact -> [compact]
    Nothing -> concat (gmapQ directCompactChildrenFromData value)

aliasRefsInData :: (Data a) => a -> [String]
aliasRefsInData value =
  case cast value of
    Just compact -> aliasRefsIn compact
    Nothing -> concat (gmapQ aliasRefsInData value)

mapCompactChildrenDataM :: (Data a) => (Expr -> Either String Expr) -> a -> Either String a
mapCompactChildrenDataM f value =
  case cast value of
    Just compact ->
      case f compact of
        Left err -> Left err
        Right compact' ->
          case cast compact' of
            Just value' -> Right value'
            Nothing -> Left "Internal error while rebuilding compact expression."
    Nothing -> gmapM (mapCompactChildrenDataM f) value

duplicateAliasNames :: [String] -> [String]
duplicateAliasNames =
  go []
  where
    go _ [] = []
    go seen (name : names)
      | name `elem` seen = name : go seen names
      | otherwise = go (name : seen) names

aliasRefsInBinderPositionsInEnvironment :: AliasEnvironment -> [String]
aliasRefsInBinderPositionsInEnvironment aliases =
  concatMap (aliasRefsInBinderPositions . snd) aliases

aliasRefsInBinderPositions :: Expr -> [String]
aliasRefsInBinderPositions compact =
  case compact of
    AliasRef _ -> []
    FunAbs v body -> aliasRefsIn v ++ aliasRefsInBinderPositions body
    DefDes v body -> aliasRefsIn v ++ aliasRefsInBinderPositions body
    Forall v body -> aliasRefsIn v ++ aliasRefsInBinderPositions body
    Forsome v body -> aliasRefsIn v ++ aliasRefsInBinderPositions body
    ForsomeU v body -> aliasRefsIn v ++ aliasRefsInBinderPositions body
    Set v body -> aliasRefsIn v ++ aliasRefsInBinderPositions body
    FunAbsQTy v q body -> aliasRefsIn v ++ aliasRefsInBinderPositions q ++ aliasRefsInBinderPositions body
    ForallQTy v q body -> aliasRefsIn v ++ aliasRefsInBinderPositions q ++ aliasRefsInBinderPositions body
    ForsomeQTy v q body -> aliasRefsIn v ++ aliasRefsInBinderPositions q ++ aliasRefsInBinderPositions body
    DefDesQTy v q body -> aliasRefsIn v ++ aliasRefsInBinderPositions q ++ aliasRefsInBinderPositions body
    Pi v q r -> aliasRefsIn v ++ aliasRefsInBinderPositions q ++ aliasRefsInBinderPositions r
    Sigma v q r -> aliasRefsIn v ++ aliasRefsInBinderPositions q ++ aliasRefsInBinderPositions r
    Sum v lower upper body -> aliasRefsIn v ++ aliasRefsInBinderPositions lower ++ aliasRefsInBinderPositions upper ++ aliasRefsInBinderPositions body
    Prod v lower upper body -> aliasRefsIn v ++ aliasRefsInBinderPositions lower ++ aliasRefsInBinderPositions upper ++ aliasRefsInBinderPositions body
    Lim v at body -> aliasRefsIn v ++ aliasRefsInBinderPositions at ++ aliasRefsInBinderPositions body
    RightLim v at body -> aliasRefsIn v ++ aliasRefsInBinderPositions at ++ aliasRefsInBinderPositions body
    LeftLim v at body -> aliasRefsIn v ++ aliasRefsInBinderPositions at ++ aliasRefsInBinderPositions body
    LimSeq v body -> aliasRefsIn v ++ aliasRefsInBinderPositions body
    Integral lower upper body v -> aliasRefsIn v ++ aliasRefsInBinderPositions lower ++ aliasRefsInBinderPositions upper ++ aliasRefsInBinderPositions body
    IterCat v lower upper body -> aliasRefsIn v ++ aliasRefsInBinderPositions lower ++ aliasRefsInBinderPositions upper ++ aliasRefsInBinderPositions body
    _ -> concatMap aliasRefsInBinderPositions (directCompactChildren compact)

type TypeAliasEnvironment = [(String, Type)]

tyAliasRefsInType :: Type -> [String]
tyAliasRefsInType ty =
  case ty of
    TyAliasRef name -> [name]
    FunTy a b -> tyAliasRefsInType a ++ tyAliasRefsInType b
    ProdTy a b -> tyAliasRefsInType a ++ tyAliasRefsInType b
    SetTy a -> tyAliasRefsInType a
    TupleTy tys -> concatMap tyAliasRefsInType tys
    _ -> []

tyAliasRefsInCompact :: Expr -> [String]
tyAliasRefsInCompact compact =
  concat (gmapQ tyAliasRefsInData compact)

tyAliasRefsInData :: (Data a) => a -> [String]
tyAliasRefsInData value =
  case cast value of
    Just ty -> tyAliasRefsInType ty
    Nothing -> concat (gmapQ tyAliasRefsInData value)

mapCompactTypesM :: (Type -> Either String Type) -> Expr -> Either String Expr
mapCompactTypesM f compact =
  gmapM (mapTypesDataM f) compact

mapTypesDataM :: (Data a) => (Type -> Either String Type) -> a -> Either String a
mapTypesDataM f value =
  case cast value of
    Just ty ->
      case f ty of
        Left err -> Left err
        Right ty' ->
          case cast ty' of
            Just value' -> Right value'
            Nothing -> Left "Internal error while rebuilding compact type."
    Nothing -> gmapM (mapTypesDataM f) value

-- Prepared alias environments -------------------------------------------------

-- Raw request definitions deliberately remain lists until reachability has
-- been established. This allows disconnected duplicate or invalid graph
-- entries to be ignored without losing source-order diagnostics.
data AliasInfo = AliasInfo
  { aliasInfoBody :: Expr,
    aliasInfoReferences :: [String],
    aliasInfoDependencies :: [String],
    aliasInfoFreeVariables :: [String],
    aliasInfoSourceOrder :: Int
  }
  deriving (Show)

data TypeAliasInfo = TypeAliasInfo
  { typeAliasInfoBody :: Type,
    typeAliasInfoReferences :: [String],
    typeAliasInfoDependencies :: [String],
    typeAliasInfoTypeId :: TypeId,
    typeAliasInfoSourceOrder :: Int
  }
  deriving (Show)

newtype TypeId = TypeId Int
  deriving (Eq, Ord, Show, Read)

data TypeNode
  = CanonBool
  | CanonBase String
  | CanonFun TypeId TypeId
  | CanonProd TypeId TypeId
  deriving (Eq, Ord, Show, Read)

data TypeContext = TypeContext
  { typeNodesById :: IntMap.IntMap TypeNode,
    typeIdsByNode :: Map.Map TypeNode TypeId,
    typeValuesById :: IntMap.IntMap Type,
    typeNextId :: Int,
    typeAliasIds :: Map.Map String TypeId,
    preferredTypeAliases :: Map.Map TypeId String
  }
  deriving (Show)

data PreparedTypeAliasEnvironment = PreparedTypeAliasEnvironment
  { preparedTypeAliasesByName :: Map.Map String TypeAliasInfo,
    preparedTypeAliasNames :: [String],
    preparedTypeAliasTopologicalOrder :: [String],
    preparedInitialTypeContext :: TypeContext
  }
  deriving (Show)

data PreparedAliasEnvironment = PreparedAliasEnvironment
  { preparedAliasesByName :: Map.Map String AliasInfo,
    preparedAliasNames :: [String],
    preparedAliasTopologicalOrder :: [String],
    preparedTypes :: PreparedTypeAliasEnvironment
  }
  deriving (Show)

data AliasGraphStats = AliasGraphStats
  { aliasGraphDefinitionCount :: Int,
    aliasGraphReferenceOccurrenceCount :: Int,
    aliasGraphUniqueDependencyCount :: Int
  }
  deriving (Eq, Show, Read)

prepareAliasEnvironment :: [String] -> AliasEnvironment -> TypeAliasEnvironment -> [Expr] -> Either String PreparedAliasEnvironment
prepareAliasEnvironment reserved aliases typeAliases roots =
  prepareAliasEnvironmentForValues reserved aliases typeAliases roots []

prepareAliasEnvironmentForValues :: [String] -> AliasEnvironment -> TypeAliasEnvironment -> [Expr] -> [Type] -> Either String PreparedAliasEnvironment
prepareAliasEnvironmentForValues reserved aliases typeAliases roots explicitTypeRoots = do
  let indexed = indexDefinitions aliases
      reachable = reachableDefinitionNames aliasRefsIn indexed (concatMap aliasRefsIn roots)
      relevantEntries = filter (\(_, (name, _)) -> name `Set.member` reachable) (zip [0 ..] aliases)
      relevant = map snd relevantEntries
  validateRelevantAliases reserved relevant roots
  let infos =
        Map.fromList
          [ ( name,
              AliasInfo
                { aliasInfoBody = body,
                  aliasInfoReferences = refs,
                  aliasInfoDependencies = nub refs,
                  aliasInfoFreeVariables = [],
                  aliasInfoSourceOrder = order
                }
            )
            | (order, (name, body)) <- relevantEntries,
              let refs = aliasRefsIn body
          ]
      sourceNames = map (fst . snd) relevantEntries
      edgeMap = Map.map aliasInfoDependencies infos
      topo = topologicalOrder sourceNames edgeMap
      infosWithFreeVariables = addEffectiveFreeVariables topo infos
      relevantBodies = map (aliasInfoBody . (infosWithFreeVariables Map.!)) sourceNames
      typeRoots = explicitTypeRoots ++ concatMap typesInCompact (roots ++ relevantBodies)
  preparedTypeEnvironment <- prepareTypeAliasEnvironment reserved typeAliases typeRoots
  case concatMap aliasRefsInBinderPositions roots of
    ref : _ -> Left ("Alias refs cannot be used as binder variables: " ++ ref)
    [] ->
      Right
        PreparedAliasEnvironment
          { preparedAliasesByName = infosWithFreeVariables,
            preparedAliasNames = sourceNames,
            preparedAliasTopologicalOrder = topo,
            preparedTypes = preparedTypeEnvironment
          }

prepareTypeAliasEnvironment :: [String] -> TypeAliasEnvironment -> [Type] -> Either String PreparedTypeAliasEnvironment
prepareTypeAliasEnvironment reserved aliases roots = do
  let indexed = indexDefinitions aliases
      reachable = reachableDefinitionNames tyAliasRefsInType indexed (concatMap tyAliasRefsInType roots)
      relevantEntries = filter (\(_, (name, _)) -> name `Set.member` reachable) (zip [0 ..] aliases)
      relevant = map snd relevantEntries
  validateRelevantTypeAliases reserved relevant roots
  let sourceNames = map (fst . snd) relevantEntries
      bodies = Map.fromList [(name, body) | (_, (name, body)) <- relevantEntries]
      edgeMap = Map.map (nub . tyAliasRefsInType) bodies
      topo = topologicalOrder sourceNames edgeMap
  contextWithAliases <- foldM (resolveTypeAlias bodies) emptyTypeContext topo
  let context = addPreferredTypeAliases relevantEntries contextWithAliases
      infos =
        Map.fromList
          [ ( name,
              TypeAliasInfo
                { typeAliasInfoBody = body,
                  typeAliasInfoReferences = refs,
                  typeAliasInfoDependencies = nub refs,
                  typeAliasInfoTypeId = typeAliasIds context Map.! name,
                  typeAliasInfoSourceOrder = order
                }
            )
            | (order, (name, body)) <- relevantEntries,
              let refs = tyAliasRefsInType body
          ]
  Right
    PreparedTypeAliasEnvironment
      { preparedTypeAliasesByName = infos,
        preparedTypeAliasNames = sourceNames,
        preparedTypeAliasTopologicalOrder = topo,
        preparedInitialTypeContext = context
      }

indexDefinitions :: [(String, a)] -> Map.Map String [(Int, a)]
indexDefinitions definitions =
  foldl'
    (\index (order, (name, body)) -> Map.insertWith (flip (++)) name [(order, body)] index)
    Map.empty
    (zip [0 ..] definitions)

reachableDefinitionNames :: (a -> [String]) -> Map.Map String [(Int, a)] -> [String] -> Set.Set String
reachableDefinitionNames references index =
  go Set.empty
  where
    go seen [] = seen
    go seen (name : pending)
      | name `Set.member` seen = go seen pending
      | otherwise =
          let bodies = map snd (Map.findWithDefault [] name index)
              next = concatMap references bodies
           in go (Set.insert name seen) (pending ++ next)

validateRelevantAliases :: [String] -> AliasEnvironment -> [Expr] -> Either String ()
validateRelevantAliases reserved aliases roots = do
  case duplicateAliasNames (map fst aliases) of
    duplicate : _ -> Left ("Duplicate alias name: " ++ duplicate)
    [] -> Right ()
  case filter (null . fst) aliases of
    _ : _ -> Left "Alias names must be non-empty."
    [] -> Right ()
  case [name | (name, _) <- aliases, name `elem` reserved] of
    name : _ -> Left ("Notation name '" ++ name ++ "' is reserved for a predefined constant.")
    [] -> Right ()
  case aliasRefsInBinderPositionsInEnvironment aliases of
    ref : _ -> Left ("Alias refs cannot be used as binder variables: " ++ ref)
    [] -> Right ()
  let names = Set.fromList (map fst aliases)
      references = concatMap (aliasRefsIn . snd) aliases ++ concatMap aliasRefsIn roots
  case filter (`Set.notMember` names) references of
    ref : _ -> Left ("Unresolved alias reference: " ++ ref)
    [] -> Right ()
  validateThreeColourCycles "Alias cycle detected: " aliases aliasRefsIn

validateRelevantTypeAliases :: [String] -> TypeAliasEnvironment -> [Type] -> Either String ()
validateRelevantTypeAliases reserved aliases roots = do
  case duplicateAliasNames (map fst aliases) of
    duplicate : _ -> Left ("Duplicate type alias name: " ++ duplicate)
    [] -> Right ()
  case filter (null . fst) aliases of
    _ : _ -> Left "Type alias names must be non-empty."
    [] -> Right ()
  case [name | (name, _) <- aliases, name `elem` reserved] of
    name : _ -> Left ("Notation name '" ++ name ++ "' is reserved for a predefined constant.")
    [] -> Right ()
  mapM_
    (\(name, body) -> case validateType body of
      Left err -> Left ("Invalid type alias '" ++ name ++ "': " ++ err)
      Right () -> Right ())
    aliases
  mapM_ validateType roots
  let names = Set.fromList (map fst aliases)
      references = concatMap (tyAliasRefsInType . snd) aliases ++ concatMap tyAliasRefsInType roots
  case filter (`Set.notMember` names) references of
    ref : _ -> Left ("Unresolved type alias reference: " ++ ref)
    [] -> Right ()
  validateThreeColourCycles "Type alias cycle detected: " aliases tyAliasRefsInType

data VisitColour = Visiting | Visited
  deriving (Eq)

validateThreeColourCycles :: String -> [(String, a)] -> (a -> [String]) -> Either String ()
validateThreeColourCycles prefix definitions references = do
  _ <- foldM (\colours name -> visit colours [] name) Map.empty sourceNames
  Right ()
  where
    sourceNames = map fst definitions
    bodies = Map.fromList definitions
    edges = Map.map (nub . references) bodies

    visit colours stack name =
      case Map.lookup name colours of
        Just Visited -> Right colours
        Just Visiting ->
          let cyclePath = dropWhile (/= name) stack ++ [name]
           in Left (prefix ++ intercalate " -> " cyclePath)
        Nothing -> do
          let marked = Map.insert name Visiting colours
          traversed <- foldM (\current dependency -> visit current (stack ++ [name]) dependency) marked (Map.findWithDefault [] name edges)
          Right (Map.insert name Visited traversed)

topologicalOrder :: [String] -> Map.Map String [String] -> [String]
topologicalOrder sourceNames edges =
  snd (foldl' visitRoot (Set.empty, []) sourceNames)
  where
    visitRoot state name = visit state name
    visit state@(seen, ordered) name
      | name `Set.member` seen = state
      | otherwise =
          let (seen', ordered') = foldl' visit (Set.insert name seen, ordered) (Map.findWithDefault [] name edges)
           in (seen', ordered' ++ [name])

addEffectiveFreeVariables :: [String] -> Map.Map String AliasInfo -> Map.Map String AliasInfo
addEffectiveFreeVariables topo infos =
  foldl' add infos topo
  where
    add current name =
      let info = current Map.! name
          dependencyFree = concatMap (aliasInfoFreeVariables . (current Map.!)) (aliasInfoDependencies info)
          free = nub (freeVariablesInSource [] (aliasInfoBody info) ++ dependencyFree)
       in Map.insert name info {aliasInfoFreeVariables = free} current

freeVariablesInSource :: [String] -> Expr -> [String]
freeVariablesInSource bound expr =
  case expr of
    AliasRef _ -> []
    Var name _ -> [name | name `notElem` bound]
    FunAbs binder body -> binderFree binder body
    DefDes binder body -> binderFree binder body
    Forall binder body -> binderFree binder body
    Forsome binder body -> binderFree binder body
    ForsomeU binder body -> binderFree binder body
    Set binder body -> binderFree binder body
    FunAbsQTy binder q body -> freeVariablesInSource bound q ++ binderFree binder body
    ForallQTy binder q body -> freeVariablesInSource bound q ++ binderFree binder body
    ForsomeQTy binder q body -> freeVariablesInSource bound q ++ binderFree binder body
    DefDesQTy binder q body -> freeVariablesInSource bound q ++ binderFree binder body
    Pi binder q body -> freeVariablesInSource bound q ++ binderFree binder body
    Sigma binder q body -> freeVariablesInSource bound q ++ binderFree binder body
    Sum binder lower upper body -> outside lower upper ++ binderFree binder body
    Prod binder lower upper body -> outside lower upper ++ binderFree binder body
    Lim binder at body -> freeVariablesInSource bound at ++ binderFree binder body
    RightLim binder at body -> freeVariablesInSource bound at ++ binderFree binder body
    LeftLim binder at body -> freeVariablesInSource bound at ++ binderFree binder body
    LimSeq binder body -> binderFree binder body
    Integral lower upper body binder -> outside lower upper ++ binderFree binder body
    IterCat binder lower upper body -> outside lower upper ++ binderFree binder body
    _ -> concatMap (freeVariablesInSource bound) (directCompactChildren expr)
  where
    binderFree (Var name _) body = freeVariablesInSource (name : bound) body
    binderFree _ body = freeVariablesInSource bound body
    outside left right = freeVariablesInSource bound left ++ freeVariablesInSource bound right

typesInCompact :: Expr -> [Type]
typesInCompact compact =
  concat (gmapQ typesInData compact)

typesInData :: Data a => a -> [Type]
typesInData value =
  case cast value of
    Just ty -> [ty]
    Nothing -> concat (gmapQ typesInData value)

lookupPreparedAlias :: String -> PreparedAliasEnvironment -> Maybe Expr
lookupPreparedAlias name environment = aliasInfoBody <$> Map.lookup name (preparedAliasesByName environment)

lookupPreparedAliasInfo :: String -> PreparedAliasEnvironment -> Maybe AliasInfo
lookupPreparedAliasInfo name environment = Map.lookup name (preparedAliasesByName environment)

preparedAliasDefinitions :: PreparedAliasEnvironment -> AliasEnvironment
preparedAliasDefinitions environment =
  [ (name, aliasInfoBody (preparedAliasesByName environment Map.! name))
    | name <- preparedAliasNames environment
  ]

lookupPreparedTypeAlias :: String -> PreparedTypeAliasEnvironment -> Maybe Type
lookupPreparedTypeAlias name environment = typeAliasInfoBody <$> Map.lookup name (preparedTypeAliasesByName environment)

aliasFreeVariablesIn :: PreparedAliasEnvironment -> Expr -> [String]
aliasFreeVariablesIn environment expr =
  nub
    [ variable
      | reference <- aliasRefsIn expr,
        Just info <- [Map.lookup reference (preparedAliasesByName environment)],
        variable <- aliasInfoFreeVariables info
    ]

allReachableAliasFreeVariables :: PreparedAliasEnvironment -> [String]
allReachableAliasFreeVariables environment =
  nub
    [ variable
      | name <- preparedAliasNames environment,
        variable <- aliasInfoFreeVariables (preparedAliasesByName environment Map.! name)
    ]

aliasGraphStats :: PreparedAliasEnvironment -> AliasGraphStats
aliasGraphStats environment =
  AliasGraphStats
    { aliasGraphDefinitionCount = length infos,
      aliasGraphReferenceOccurrenceCount = sum (map (length . aliasInfoReferences) infos),
      aliasGraphUniqueDependencyCount = sum (map (length . aliasInfoDependencies) infos)
    }
  where
    infos = map (preparedAliasesByName environment Map.!) (preparedAliasNames environment)

emptyTypeContext :: TypeContext
emptyTypeContext =
  TypeContext
    { typeNodesById = IntMap.singleton 0 CanonBool,
      typeIdsByNode = Map.singleton CanonBool (TypeId 0),
      typeValuesById = IntMap.singleton 0 (ResolvedTy 0 BoolTy),
      typeNextId = 1,
      typeAliasIds = Map.empty,
      preferredTypeAliases = Map.empty
    }

resolveTypeAlias :: Map.Map String Type -> TypeContext -> String -> Either String TypeContext
resolveTypeAlias bodies context name = do
  body <- maybe (Left ("Unresolved type alias reference: " ++ name)) Right (Map.lookup name bodies)
  (resolvedContext, typeId) <- resolveTypeCanonical context body
  Right resolvedContext {typeAliasIds = Map.insert name typeId (typeAliasIds resolvedContext)}

addPreferredTypeAliases :: [(Int, (String, Type))] -> TypeContext -> TypeContext
addPreferredTypeAliases entries context =
  context
    { preferredTypeAliases =
        foldl'
          (\preferred (_, (name, _)) ->
            let typeId = typeAliasIds context Map.! name
             in Map.insertWith (\_ existing -> existing) typeId name preferred)
          Map.empty
          entries
    }

resolveTypeCanonical :: TypeContext -> Type -> Either String (TypeContext, TypeId)
resolveTypeCanonical context ty =
  case ty of
    BoolTy -> Right (context, TypeId 0)
    BaseTy name -> Right (internTypeNode (CanonBase name) context)
    FunTy domain codomain -> resolveBinary CanonFun context domain codomain
    ProdTy left right -> resolveBinary CanonProd context left right
    SetTy element -> do
      (context1, elementId) <- resolveTypeCanonical context element
      let surface = SetTy (canonicalTypeValue context1 elementId)
      Right (internTypeNodeWithValue (CanonFun elementId (TypeId 0)) surface context1)
    TupleTy [] -> Left tupleTypeErrorMessage
    TupleTy [component] -> resolveTypeCanonical context component
    TupleTy (component : rest) -> resolveBinary CanonProd context component (TupleTy rest)
    TyAliasRef name ->
      case Map.lookup name (typeAliasIds context) of
        Nothing -> Left ("Unresolved type alias reference: " ++ name)
        Just typeId -> Right (context, typeId)
    ResolvedTy typeId body
      | IntMap.member typeId (typeNodesById context) -> Right (context, TypeId typeId)
      | otherwise -> resolveTypeCanonical context body
  where
    resolveBinary constructor current left right = do
      (context1, leftId) <- resolveTypeCanonical current left
      (context2, rightId) <- resolveTypeCanonical context1 right
      Right (internTypeNode (constructor leftId rightId) context2)

internTypeNode :: TypeNode -> TypeContext -> (TypeContext, TypeId)
internTypeNode node context = internTypeNodeWithValue node (typeNodeValue context node) context

internTypeNodeWithValue :: TypeNode -> Type -> TypeContext -> (TypeContext, TypeId)
internTypeNodeWithValue node surface context =
  case Map.lookup node (typeIdsByNode context) of
    Just typeId -> (context, typeId)
    Nothing ->
      let next = typeNextId context
          typeId = TypeId next
          value = ResolvedTy next surface
       in ( context
              { typeNodesById = IntMap.insert next node (typeNodesById context),
                typeIdsByNode = Map.insert node typeId (typeIdsByNode context),
                typeValuesById = IntMap.insert next value (typeValuesById context),
                typeNextId = next + 1
              },
            typeId
          )

typeNodeValue :: TypeContext -> TypeNode -> Type
typeNodeValue _ CanonBool = BoolTy
typeNodeValue _ (CanonBase name) = BaseTy name
typeNodeValue context (CanonFun domain codomain) = FunTy (canonicalTypeValue context domain) (canonicalTypeValue context codomain)
typeNodeValue context (CanonProd left right) = ProdTy (canonicalTypeValue context left) (canonicalTypeValue context right)

canonicalTypeValue :: TypeContext -> TypeId -> Type
canonicalTypeValue context (TypeId typeId) =
  case IntMap.lookup typeId (typeValuesById context) of
    Just value -> value
    Nothing -> error ("Unknown canonical type ID: " ++ show typeId)

lookupTypeNode :: TypeContext -> TypeId -> TypeNode
lookupTypeNode context (TypeId typeId) =
  case IntMap.lookup typeId (typeNodesById context) of
    Just node -> node
    Nothing -> error ("Unknown canonical type ID: " ++ show typeId)

canonicalBoolType :: TypeId
canonicalBoolType = TypeId 0

canonicalBaseType :: String -> TypeContext -> (TypeContext, TypeId)
canonicalBaseType name = internTypeNode (CanonBase name)

canonicalFunctionType :: TypeId -> TypeId -> TypeContext -> (TypeContext, TypeId)
canonicalFunctionType domain codomain = internTypeNode (CanonFun domain codomain)

canonicalProductType :: TypeId -> TypeId -> TypeContext -> (TypeContext, TypeId)
canonicalProductType left right = internTypeNode (CanonProd left right)

canonicalSetType :: TypeId -> TypeContext -> (TypeContext, TypeId)
canonicalSetType element = canonicalFunctionType element canonicalBoolType

canonicalFunctionParts :: TypeContext -> TypeId -> Maybe (TypeId, TypeId)
canonicalFunctionParts context typeId =
  case lookupTypeNode context typeId of
    CanonFun domain codomain -> Just (domain, codomain)
    _ -> Nothing

canonicalProductParts :: TypeContext -> TypeId -> Maybe (TypeId, TypeId)
canonicalProductParts context typeId =
  case lookupTypeNode context typeId of
    CanonProd left right -> Just (left, right)
    _ -> Nothing

canonicalSetElement :: TypeContext -> TypeId -> Maybe TypeId
canonicalSetElement context typeId =
  case canonicalFunctionParts context typeId of
    Just (element, result) | result == canonicalBoolType -> Just element
    _ -> Nothing

preferredAliasForType :: TypeContext -> TypeId -> Maybe String
preferredAliasForType context typeId = Map.lookup typeId (preferredTypeAliases context)
