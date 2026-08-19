{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import ApiCommon
import CompactEquivalenceApi (valuesIdenticalMessage)
import qualified CompactNotation as C
import qualified CompactNotation.Builtins as Builtins
import CompactToFormal (formalHaskellWithEnvironment, formalLatexWithEnvironment)
import qualified CompactToLatex as CL
import CompactUnfoldApi (compactUnfoldStepMessage, compactUnfoldStepRequestMessage, typeUnfoldStepRequestMessage)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad.Trans (liftIO)
import Data.Aeson
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import GHC.Generics
import Network.HTTP.Types.Status (statusCode)
import Network.Wai
import Network.Wai.Application.Static
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setBeforeMainLoop, setPort)
import Network.Wai.Middleware.Cors
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)
import Web.Scotty

data AliasTraceMessage = AliasTraceMessage
  { name :: String,
    tracePath :: String
  }
  deriving (Show, Generic, Read)

instance ToJSON AliasTraceMessage where
  toJSON (AliasTraceMessage aliasName aliasPath) = object ["name" .= aliasName, "path" .= aliasPath]

data FormalMessage = FormalMessage
  { message :: String,
    path :: String,
    error :: String,
    expectedType :: Maybe String,
    actualType :: Maybe String,
    expectedTypeExpanded :: Maybe String,
    actualTypeExpanded :: Maybe String,
    aliasTrace :: [AliasTraceMessage]
  }
  deriving (Show, Generic, Read)

instance ToJSON FormalMessage where
  toJSON (FormalMessage responseMessage responsePath responseError responseExpected responseActual responseExpectedExpanded responseActualExpanded responseTrace) =
    object
      ( [ "message" .= responseMessage,
          "path" .= responsePath,
          "error" .= responseError,
          "expectedType" .= responseExpected,
          "actualType" .= responseActual,
          "expectedTypeExpanded" .= responseExpectedExpanded,
          "actualTypeExpanded" .= responseActualExpanded
        ]
          ++ ["aliasTrace" .= responseTrace | not (null responseTrace)]
      )

formalErrorMessage :: String -> FormalMessage
formalErrorMessage msg = FormalMessage "" "" msg Nothing Nothing Nothing Nothing []

formalSuccessMessage :: String -> FormalMessage
formalSuccessMessage msg = FormalMessage msg "" "" Nothing Nothing Nothing Nothing []

formalPartialErrorMessage :: String -> String -> FormalMessage
formalPartialErrorMessage msg err = FormalMessage msg "" err Nothing Nothing Nothing Nothing []

formalTypeErrorMessage :: C.TypeContext -> C.TypeCheckError -> FormalMessage
formalTypeErrorMessage context err =
  FormalMessage
    ""
    (C.typeCheckErrorPath err)
    (C.typeCheckErrorMessage err)
    expectedLatex
    actualLatex
    expectedExpanded
    actualExpanded
    [AliasTraceMessage (C.aliasTraceName trace) (C.aliasTracePath trace) | trace <- C.typeCheckErrorAliasTrace err]
  where
    (expectedLatex, expectedExpanded) = renderTypePair (C.typeCheckErrorExpected err)
    (actualLatex, actualExpanded) = renderTypePair (C.typeCheckErrorActual err)
    renderTypePair Nothing = (Nothing, Nothing)
    renderTypePair (Just ty) =
      let preferred = preferredTypeLatex context ty
          expanded = resolvedTypeLatex ty
       in (Just preferred, if preferred == expanded then Nothing else Just expanded)

data CompactRequest = CompactRequest String [AliasRequest] [TypeAliasRequest]
  deriving (Show)

instance FromJSON CompactRequest where
  parseJSON = withObject "CompactRequest" $ \obj ->
    CompactRequest
      <$> obj .: "expr"
      <*> obj .:? "aliases" .!= []
      <*> obj .:? "typeAliases" .!= []

data TypeRequest = TypeRequest String [TypeAliasRequest]
  deriving (Show)

instance FromJSON TypeRequest where
  parseJSON = withObject "TypeRequest" $ \obj ->
    TypeRequest
      <$> obj .: "type"
      <*> obj .:? "typeAliases" .!= []

parseCompactRequest :: TL.Text -> Either String (C.Expr, C.AliasEnvironment, C.TypeAliasEnvironment)
parseCompactRequest raw = do
  CompactRequest rawExpr rawAliases rawTypeAliases <-
    case eitherDecode (TLE.encodeUtf8 raw) of
      Left msg -> Left ("Could not parse compact request: " ++ msg)
      Right request -> Right request
  compact <- maybe (Left parseCompactErrorMessage) Right (readMaybe rawExpr)
  aliases <- parseAliasEnvironment rawAliases
  typeAliases <- parseTypeAliasEnvironment rawTypeAliases
  Right (compact, aliases, typeAliases)

parseTypeRequest :: TL.Text -> Either String (C.Type, C.TypeAliasEnvironment)
parseTypeRequest raw = do
  TypeRequest rawType rawTypeAliases <-
    case eitherDecode (TLE.encodeUtf8 raw) of
      Left msg -> Left ("Could not parse type request: " ++ msg)
      Right request -> Right request
  ty <-
    maybe
      (Left "Could not parse compact type. Use a Haskell Type value, e.g. FunTy (BaseTy \"a\") BoolTy.")
      Right
      (readMaybe rawType)
  typeAliases <- parseTypeAliasEnvironment rawTypeAliases
  Right (ty, typeAliases)

prepareCompactEnvironment :: C.Expr -> C.AliasEnvironment -> C.TypeAliasEnvironment -> Either String C.PreparedAliasEnvironment
prepareCompactEnvironment compact aliases typeAliases =
  C.prepareAliasEnvironment Builtins.predefinedConstantNames aliases typeAliases [compact]

renderLatexWithValidation :: Either String () -> String -> IO FormalMessage
renderLatexWithValidation validation rendered = do
  result <- try (evaluate (forceString rendered)) :: IO (Either SomeException String)
  pure $ case result of
    Left err -> formalErrorMessage (either id (const (exceptionMessage err)) validation)
    Right latex -> either (formalPartialErrorMessage latex) (const (formalSuccessMessage latex)) validation

compactToLatexWithAliases :: TL.Text -> IO FormalMessage
compactToLatexWithAliases raw =
  case parseCompactRequest raw of
    Left msg -> pure (formalErrorMessage msg)
    Right (compact, aliases, typeAliases) ->
      renderLatexWithValidation
        (() <$ prepareCompactEnvironment compact aliases typeAliases)
        (CL.compactToLatex compact)

compactToSelectableLatexWithAliases :: TL.Text -> IO FormalMessage
compactToSelectableLatexWithAliases raw =
  case parseCompactRequest raw of
    Left msg -> pure (formalErrorMessage msg)
    Right (compact, aliases, typeAliases) ->
      renderLatexWithValidation
        (() <$ prepareCompactEnvironment compact aliases typeAliases)
        (CL.compactToSelectableLatex compact)

analyzeCompactWithAliases :: TL.Text -> IO FormalMessage
analyzeCompactWithAliases raw =
  case parseCompactRequest raw of
    Left msg -> pure (formalErrorMessage msg)
    Right (compact, aliases, typeAliases) ->
      case prepareCompactEnvironment compact aliases typeAliases of
        Left msg -> renderLatexWithValidation (Left msg) (CL.compactToSelectableLatex compact)
        Right environment -> do
          let checker0 = C.prepareTypeChecker environment
              (checker, result) = C.typeCheckPrepared checker0 compact
          rendered <- try (evaluate (forceString (CL.compactToSelectableLatex compact))) :: IO (Either SomeException String)
          pure $ case rendered of
            Left err -> formalErrorMessage (exceptionMessage err)
            Right latex ->
              case result of
                Left typeError -> (formalTypeErrorMessage (C.typeCheckerTypeContext checker) typeError) {message = latex}
                Right _ -> formalSuccessMessage latex

convertCompactWithAliases :: TL.Text -> IO FormalMessage
convertCompactWithAliases = renderFormal formalHaskellWithEnvironment

compactToFormalLatexWithAliases :: TL.Text -> IO FormalMessage
compactToFormalLatexWithAliases = renderFormal formalLatexWithEnvironment

renderFormal :: (C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> Either String String) -> TL.Text -> IO FormalMessage
renderFormal renderer raw =
  case parseCompactRequest raw of
    Left msg -> pure (formalErrorMessage msg)
    Right (compact, aliases, typeAliases) ->
      case prepareCompactEnvironment compact aliases typeAliases of
        Left msg -> pure (formalErrorMessage msg)
        Right environment -> do
          let checker0 = C.prepareTypeChecker environment
              (checker, result) = C.typeCheckPrepared checker0 compact
          case result of
            Left typeError -> pure (formalTypeErrorMessage (C.typeCheckerTypeContext checker) typeError)
            Right _ -> do
              rendered <- try (evaluate (forceEitherString (renderer environment checker compact))) :: IO (Either SomeException (Either String String))
              pure $ case rendered of
                Left err -> formalErrorMessage (exceptionMessage err)
                Right (Left msg) -> formalErrorMessage msg
                Right (Right output) -> formalSuccessMessage output

compactTypeWithAliases :: TL.Text -> IO FormalMessage
compactTypeWithAliases = renderCompactType (\context typeId -> resolvedTypeHaskell (C.canonicalTypeValue context typeId))

compactTypeLatexWithAliases :: TL.Text -> IO FormalMessage
compactTypeLatexWithAliases = renderCompactType (\context typeId -> resolvedTypeLatex (C.canonicalTypeValue context typeId))

renderCompactType :: (C.TypeContext -> C.TypeId -> String) -> TL.Text -> IO FormalMessage
renderCompactType renderer raw =
  case parseCompactRequest raw of
    Left msg -> pure (formalErrorMessage msg)
    Right (compact, aliases, typeAliases) ->
      case prepareCompactEnvironment compact aliases typeAliases of
        Left msg -> pure (formalErrorMessage msg)
        Right environment -> do
          let checker0 = C.prepareTypeChecker environment
              (checker, result) = C.typeCheckPrepared checker0 compact
              context = C.typeCheckerTypeContext checker
          pure $ case result of
            Left typeError -> formalTypeErrorMessage context typeError
            Right typeId -> formalSuccessMessage (renderer context typeId)

checkCompactTypeWithAliases :: TL.Text -> IO FormalMessage
checkCompactTypeWithAliases raw =
  case parseCompactRequest raw of
    Left msg -> pure (formalErrorMessage msg)
    Right (compact, aliases, typeAliases) ->
      case prepareCompactEnvironment compact aliases typeAliases of
        Left msg -> pure (formalErrorMessage msg)
        Right environment ->
          let checker0 = C.prepareTypeChecker environment
              (checker, result) = C.typeCheckPrepared checker0 compact
           in pure $ case result of
                Left typeError -> formalTypeErrorMessage (C.typeCheckerTypeContext checker) typeError
                Right _ -> formalSuccessMessage "Correctly typed."

typeToLatexWithAliases :: TL.Text -> IO FormalMessage
typeToLatexWithAliases = renderCompactTypeValue CL.typeToLatex

typeToSelectableLatexWithAliases :: TL.Text -> IO FormalMessage
typeToSelectableLatexWithAliases = renderCompactTypeValue CL.typeToSelectableLatex

renderCompactTypeValue :: (C.Type -> String) -> TL.Text -> IO FormalMessage
renderCompactTypeValue renderer raw =
  case parseTypeRequest raw of
    Left msg -> pure (formalErrorMessage msg)
    Right (ty, typeAliases) ->
      renderLatexWithValidation
        (() <$ C.prepareTypeAliasEnvironment Builtins.predefinedConstantNames typeAliases [ty])
        (renderer ty)

forceEitherString :: Either String String -> Either String String
forceEitherString (Left msg) = Left msg
forceEitherString (Right output) = forceString output `seq` Right output

resolvedTypeHaskell :: C.Type -> String
resolvedTypeHaskell = renderAt 0
  where
    renderAt precedence ty =
      case unwrapResolvedType ty of
        C.BoolTy -> "BoolTy"
        C.BaseTy typeName -> parenthesize (precedence > 10) ("BaseTy " ++ show typeName)
        C.FunTy domain codomain -> parenthesize (precedence > 10) ("FunTy " ++ renderAt 11 domain ++ " " ++ renderAt 11 codomain)
        C.ProdTy left right -> parenthesize (precedence > 10) ("ProdTy " ++ renderAt 11 left ++ " " ++ renderAt 11 right)
        C.SetTy element -> parenthesize (precedence > 10) ("SetTy " ++ renderAt 11 element)
        C.TupleTy components -> parenthesize (precedence > 10) ("TupleTy [" ++ joinWith ", " (map (renderAt 0) components) ++ "]")
        C.TyAliasRef aliasName -> parenthesize (precedence > 10) ("TyAliasRef " ++ show aliasName)
        C.ResolvedTy _ body -> renderAt precedence body
    parenthesize True rendered = "(" ++ rendered ++ ")"
    parenthesize False rendered = rendered

resolvedTypeLatex :: C.Type -> String
resolvedTypeLatex ty =
  case unwrapResolvedType ty of
    C.ResolvedTy _ body -> resolvedTypeLatex body
    unwrapped -> CL.typeToLatex unwrapped

preferredTypeLatex :: C.TypeContext -> C.Type -> String
preferredTypeLatex context ty =
  case ty of
    C.ResolvedTy identifier body ->
      case C.preferredAliasForType context (C.TypeId identifier) of
        Just aliasName -> CL.typeToLatex (C.TyAliasRef aliasName)
        Nothing -> preferredTypeLatex context body
    C.FunTy domain codomain -> "\\cFunTy {" ++ preferredTypeLatex context domain ++ "} {" ++ preferredTypeLatex context codomain ++ "}"
    C.ProdTy left right -> "\\cProdTy {" ++ preferredTypeLatex context left ++ "} {" ++ preferredTypeLatex context right ++ "}"
    C.SetTy element -> "\\cSetTy {" ++ preferredTypeLatex context element ++ "}"
    C.TupleTy components -> CL.typeToLatex (C.TupleTy (map unwrapResolvedType components))
    _ -> CL.typeToLatex ty

unwrapResolvedType :: C.Type -> C.Type
unwrapResolvedType (C.ResolvedTy _ body) = body
unwrapResolvedType ty = ty

joinWith :: String -> [String] -> String
joinWith _ [] = ""
joinWith _ [part] = part
joinWith separator (part : rest) = part ++ separator ++ joinWith separator rest

main :: IO ()
main = do
  configuredPort <- lookupEnv "ALONZO_PORT"
  let port = maybe 3000 (maybe 3000 id . readMaybe) configuredPort
  let settings = setPort port $ setBeforeMainLoop (putStrLn ("Editor is running on localhost:" ++ show port) >> hFlush stdout) defaultSettings
  let staticFiles = staticApp (defaultFileServerSettings "editor/public")
  apiApp <- scottyApp $ do
    middleware simpleCors
    post "/compactUnfoldStep" $ do
      raw <- body
      json =<< liftIO (compactUnfoldStepMessage (TL.unpack (TLE.decodeUtf8 raw)))
    post "/compactUnfoldStepWithAliases" $ do
      raw <- body
      json =<< liftIO (compactUnfoldStepRequestMessage (TLE.decodeUtf8 raw))
    post "/typeUnfoldStepWithAliases" $ do
      raw <- body
      json =<< liftIO (typeUnfoldStepRequestMessage (TLE.decodeUtf8 raw))
    post "/typeToLatexWithAliases" $ body >>= liftIO . typeToLatexWithAliases . TLE.decodeUtf8 >>= json
    post "/typeToSelectableLatexWithAliases" $ body >>= liftIO . typeToSelectableLatexWithAliases . TLE.decodeUtf8 >>= json
    post "/compactToFormalWithAliases" $ body >>= liftIO . convertCompactWithAliases . TLE.decodeUtf8 >>= json
    post "/compactToLatexWithAliases" $ body >>= liftIO . compactToLatexWithAliases . TLE.decodeUtf8 >>= json
    post "/compactToFormalLatexWithAliases" $ body >>= liftIO . compactToFormalLatexWithAliases . TLE.decodeUtf8 >>= json
    post "/compactTypeWithAliases" $ body >>= liftIO . compactTypeWithAliases . TLE.decodeUtf8 >>= json
    post "/compactTypeLatexWithAliases" $ body >>= liftIO . compactTypeLatexWithAliases . TLE.decodeUtf8 >>= json
    post "/compactToSelectableLatexWithAliases" $ body >>= liftIO . compactToSelectableLatexWithAliases . TLE.decodeUtf8 >>= json
    post "/analyzeCompactWithAliases" $ body >>= liftIO . analyzeCompactWithAliases . TLE.decodeUtf8 >>= json
    post "/isCorrectlyTypedWithAliases" $ body >>= liftIO . checkCompactTypeWithAliases . TLE.decodeUtf8 >>= json
    post "/valuesIdenticalWithAliases" $ body >>= liftIO . valuesIdenticalMessage . TLE.decodeUtf8 >>= json
  runSettings settings $ \request respond ->
    apiApp request $ \response ->
      if statusCode (responseStatus response) == 404
        then staticFiles request respond
        else respond response
