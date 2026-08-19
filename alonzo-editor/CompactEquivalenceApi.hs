{-# LANGUAGE OverloadedStrings #-}

module CompactEquivalenceApi
  ( valuesIdenticalMessage,
  )
where

import ApiCommon
import CompactEquivalence (ComparableValue (..), valuesPresentIdenticalPrepared)
import CompactNotation (Expr)
import qualified CompactNotation as C
import qualified CompactNotation.Builtins as Builtins
import Control.Exception (SomeException, evaluate, try)
import Data.Aeson
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Text.Read (readMaybe)

data OperandRequest = OperandRequest String String

instance FromJSON OperandRequest where
  parseJSON = withObject "OperandRequest" $ \obj ->
    OperandRequest
      <$> obj .: "kind"
      <*> obj .: "value"

data EquivalenceRequest = EquivalenceRequest OperandRequest OperandRequest [AliasRequest] [TypeAliasRequest]

instance FromJSON EquivalenceRequest where
  parseJSON = withObject "EquivalenceRequest" $ \obj ->
    EquivalenceRequest
      <$> obj .: "left"
      <*> obj .: "right"
      <*> obj .:? "aliases" .!= []
      <*> obj .:? "typeAliases" .!= []

data EquivalenceMessage = EquivalenceMessage String Bool

instance ToJSON EquivalenceMessage where
  toJSON (EquivalenceMessage err identical) =
    object
      [ "error" .= err,
        "identical" .= identical
      ]

equivError :: String -> EquivalenceMessage
equivError msg =
  EquivalenceMessage msg False

parseOperand :: OperandRequest -> Either String ComparableValue
parseOperand (OperandRequest kind value) =
  case kind of
    "expr" ->
      case readMaybe value :: Maybe Expr of
        Nothing -> Left parseCompactErrorMessage
        Just compact -> Right (CExpr compact)
    "type" ->
      case readMaybe value :: Maybe C.Type of
        Nothing -> Left "Could not parse compact type. Use a Haskell Type value, e.g. FunTy (BaseTy \"a\") BoolTy."
        Just ty -> Right (CType ty)
    _ ->
      Left ("Unknown value kind: '" ++ kind ++ "'. Expected \"expr\" or \"type\".")

forceIdentical :: Either String Bool -> Either String Bool
forceIdentical (Left msg) = Left msg
forceIdentical (Right identical) = identical `seq` Right identical

valuesIdenticalMessage :: TL.Text -> IO EquivalenceMessage
valuesIdenticalMessage raw =
  case eitherDecode (TLE.encodeUtf8 raw) :: Either String EquivalenceRequest of
    Left msg ->
      pure (equivError ("Could not parse comparison request: " ++ msg))
    Right (EquivalenceRequest rawLeft rawRight rawAliases rawTypeAliases) ->
      case (parseAliasEnvironment rawAliases, parseTypeAliasEnvironment rawTypeAliases, parseOperand rawLeft, parseOperand rawRight) of
        (Left msg, _, _, _) -> pure (equivError msg)
        (_, Left msg, _, _) -> pure (equivError msg)
        (_, _, Left msg, _) -> pure (equivError msg)
        (_, _, _, Left msg) -> pure (equivError msg)
        (Right aliases, Right tyAliases, Right left, Right right) ->
          case C.prepareAliasEnvironmentForValues Builtins.predefinedConstantNames aliases tyAliases (expressionRoots [left, right]) (typeRoots [left, right]) of
            Left msg -> pure (equivError msg)
            Right environment -> do
              let checker = C.prepareTypeChecker environment
              comparison <-
                try (evaluate (forceIdentical (valuesPresentIdenticalPrepared environment checker left right))) ::
                  IO (Either SomeException (Either String Bool))
              pure $ case comparison of
                Left err -> equivError (exceptionMessage err)
                Right (Left msg) -> equivError msg
                Right (Right identical) -> EquivalenceMessage "" identical
  where
    expressionRoots values = [expr | CExpr expr <- values]
    typeRoots values = [ty | CType ty <- values]
