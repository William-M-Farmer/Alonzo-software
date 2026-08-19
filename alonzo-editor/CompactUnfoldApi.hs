{-# LANGUAGE OverloadedStrings #-}

module CompactUnfoldApi
  ( compactUnfoldStepMessage,
    compactUnfoldStepRequestMessage,
    typeUnfoldStepRequestMessage,
  )
where

import ApiCommon
import CompactJson
import qualified CompactNotation as C
import qualified CompactNotation.Builtins as Builtins
import CompactUnfold (isCoreCompactHead, oneStepExceedsLimit, preparedUnfoldUsedNames, unfoldPreparedHead)
import Control.Exception (SomeException, evaluate, try)
import Data.Aeson
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Text.Read (readMaybe)

data UnfoldStepMessage = UnfoldStepMessage String Bool (Maybe Value)
  deriving (Show)

instance ToJSON UnfoldStepMessage where
  toJSON (UnfoldStepMessage err didUnfold unfoldedExpr) =
    object ["error" .= err, "didUnfold" .= didUnfold, "expr" .= unfoldedExpr]

data UnfoldRequest = UnfoldRequest String [AliasRequest] [TypeAliasRequest]
  deriving (Show)

instance FromJSON UnfoldRequest where
  parseJSON = withObject "UnfoldRequest" $ \obj ->
    UnfoldRequest
      <$> obj .: "expr"
      <*> obj .:? "aliases" .!= []
      <*> obj .:? "typeAliases" .!= []

data TypeUnfoldRequest = TypeUnfoldRequest String [TypeAliasRequest]
  deriving (Show)

instance FromJSON TypeUnfoldRequest where
  parseJSON = withObject "TypeUnfoldRequest" $ \obj ->
    TypeUnfoldRequest
      <$> obj .: "type"
      <*> obj .:? "typeAliases" .!= []

unfoldStepError :: String -> UnfoldStepMessage
unfoldStepError msg = UnfoldStepMessage msg False Nothing

unfoldStepNoStep :: UnfoldStepMessage
unfoldStepNoStep = UnfoldStepMessage "" False Nothing

compactUnfoldStepMessage :: String -> IO UnfoldStepMessage
compactUnfoldStepMessage raw =
  compactUnfoldStepWithDefinitions [] [] raw

compactUnfoldStepRequestMessage :: TL.Text -> IO UnfoldStepMessage
compactUnfoldStepRequestMessage raw =
  case eitherDecode (TLE.encodeUtf8 raw) of
    Left msg -> pure (unfoldStepError ("Could not parse unfold request: " ++ msg))
    Right (UnfoldRequest rawExpr rawAliases rawTypeAliases) ->
      case (parseAliasEnvironment rawAliases, parseTypeAliasEnvironment rawTypeAliases) of
        (Left msg, _) -> pure (unfoldStepError msg)
        (_, Left msg) -> pure (unfoldStepError msg)
        (Right aliases, Right typeAliases) -> compactUnfoldStepWithDefinitions aliases typeAliases rawExpr

compactUnfoldStepWithDefinitions :: C.AliasEnvironment -> C.TypeAliasEnvironment -> String -> IO UnfoldStepMessage
compactUnfoldStepWithDefinitions aliases typeAliases raw =
  case readMaybe raw of
    Nothing -> pure (unfoldStepError parseCompactErrorMessage)
    Just compact ->
      case C.prepareAliasEnvironment Builtins.predefinedConstantNames aliases typeAliases [compact] of
        Left msg -> pure (unfoldStepError msg)
        Right environment -> do
          let checker0 = C.prepareTypeChecker environment
              (checker1, inputResult) = C.typeCheckPrepared checker0 compact
          case inputResult of
            Left err -> pure (unfoldStepError (C.typeCheckErrorMessage err))
            Right inputType
              | isCoreCompactHead compact -> pure unfoldStepNoStep
              | oneStepExceedsLimit compact -> pure (unfoldStepError "One-step result exceeds the 25,000-node output limit.")
              | otherwise -> do
                  let used = preparedUnfoldUsedNames environment compact
                  stepResult <- try (evaluate (unfoldPreparedHead environment checker1 compact used)) :: IO (Either SomeException (C.Expr, [String]))
                  case stepResult of
                    Left err -> pure (unfoldStepError (exceptionMessage err))
                    Right (unfolded, _) -> do
                      let (checker2, outputResult) = C.typeCheckPrepared checker1 unfolded
                      case outputResult of
                        Left err -> pure (unfoldStepError (C.typeCheckErrorMessage err))
                        Right outputType
                          | outputType /= inputType -> pure (unfoldStepError "One-step unfolding changed the expression type.")
                          | otherwise ->
                              case externalizeExpressionTypes (C.typeCheckerTypeContext checker2) unfolded of
                                Left msg -> pure (unfoldStepError msg)
                                Right external -> pure (UnfoldStepMessage "" True (Just (compactToJson external)))

typeUnfoldStepRequestMessage :: TL.Text -> IO UnfoldStepMessage
typeUnfoldStepRequestMessage raw =
  case eitherDecode (TLE.encodeUtf8 raw) of
    Left msg -> pure (unfoldStepError ("Could not parse type unfold request: " ++ msg))
    Right (TypeUnfoldRequest rawType rawTypeAliases) ->
      case (readMaybe rawType, parseTypeAliasEnvironment rawTypeAliases) of
        (Nothing, _) -> pure (unfoldStepError "Could not parse compact type. Use a Haskell Type value, e.g. FunTy (BaseTy \"a\") BoolTy.")
        (_, Left msg) -> pure (unfoldStepError msg)
        (Just ty, Right typeAliases) ->
          case C.prepareTypeAliasEnvironment Builtins.predefinedConstantNames typeAliases [ty] of
            Left msg -> pure (unfoldStepError msg)
            Right environment ->
              case typeUnfoldPrepared environment ty of
                Left msg -> pure (unfoldStepError msg)
                Right Nothing -> pure unfoldStepNoStep
                Right (Just unfolded) -> pure (UnfoldStepMessage "" True (Just (typeToJson unfolded)))

typeUnfoldPrepared :: C.PreparedTypeAliasEnvironment -> C.Type -> Either String (Maybe C.Type)
typeUnfoldPrepared environment ty =
  case ty of
    C.SetTy element -> Right (Just (C.FunTy element C.BoolTy))
    C.TupleTy [] -> Left C.tupleTypeErrorMessage
    C.TupleTy [component] -> Right (Just component)
    C.TupleTy [left, right] -> Right (Just (C.ProdTy left right))
    C.TupleTy (component : rest) -> Right (Just (C.ProdTy component (C.TupleTy rest)))
    C.TyAliasRef name ->
      case C.lookupPreparedTypeAlias name environment of
        Nothing -> Left ("Unresolved type alias reference: " ++ name)
        Just body -> Right (Just body)
    _ -> Right Nothing

externalizeExpressionTypes :: C.TypeContext -> C.Expr -> Either String C.Expr
externalizeExpressionTypes context =
  C.mapCompactTypesM (Right . externalizeType context)

externalizeType :: C.TypeContext -> C.Type -> C.Type
externalizeType context ty =
  case ty of
    C.ResolvedTy identifier body ->
      case C.preferredAliasForType context (C.TypeId identifier) of
        Just name -> C.TyAliasRef name
        Nothing -> externalizeType context body
    C.FunTy domain codomain -> C.FunTy (externalizeType context domain) (externalizeType context codomain)
    C.ProdTy left right -> C.ProdTy (externalizeType context left) (externalizeType context right)
    C.SetTy element -> C.SetTy (externalizeType context element)
    C.TupleTy components -> C.TupleTy (map (externalizeType context) components)
    _ -> ty
