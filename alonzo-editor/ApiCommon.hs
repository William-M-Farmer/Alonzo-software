{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module ApiCommon where

import CompactNotation (Expr)
import qualified CompactNotation as C
import Control.Exception (ErrorCall (ErrorCall), SomeException, displayException, fromException)
import Data.Aeson
import GHC.Generics
import Text.Read (readMaybe)

data AliasRequest = AliasRequest String String
  deriving (Show)

instance FromJSON AliasRequest where
  parseJSON = withObject "AliasRequest" $ \obj ->
    AliasRequest
      <$> obj .: "name"
      <*> obj .: "expr"

data TypeAliasRequest = TypeAliasRequest String String
  deriving (Show)

instance FromJSON TypeAliasRequest where
  parseJSON = withObject "TypeAliasRequest" $ \obj ->
    TypeAliasRequest
      <$> obj .: "name"
      <*> obj .: "type"

forceString :: String -> String
forceString s = length s `seq` s

exceptionMessage :: SomeException -> String
exceptionMessage err =
  case fromException err of
    Just (ErrorCall msg) -> msg
    Nothing -> displayException err

parseCompactErrorMessage :: String
parseCompactErrorMessage =
  "Could not parse compact expression. Use a Haskell Expr value, e.g. Var \"x\" BoolTy."

parseAliasEnvironment :: [AliasRequest] -> Either String C.AliasEnvironment
parseAliasEnvironment =
  go []
  where
    go parsed [] = Right (reverse parsed)
    go parsed (AliasRequest aliasName rawExpr : rest) =
      case readMaybe rawExpr :: Maybe Expr of
        Nothing -> Left ("Could not parse compact expression for alias '" ++ aliasName ++ "'.")
        Just compact -> go ((aliasName, compact) : parsed) rest

parseTypeAliasEnvironment :: [TypeAliasRequest] -> Either String C.TypeAliasEnvironment
parseTypeAliasEnvironment =
  go []
  where
    go parsed [] = Right (reverse parsed)
    go parsed (TypeAliasRequest aliasName rawType : rest) =
      case readMaybe rawType :: Maybe C.Type of
        Nothing -> Left ("Could not parse compact type for type alias '" ++ aliasName ++ "'.")
        Just ty -> go ((aliasName, ty) : parsed) rest
