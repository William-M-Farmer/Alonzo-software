module CompactToFormal
  ( formalHaskellWithEnvironment,
    formalLatexWithEnvironment,
    formalNodeLimit,
    formalByteLimit,
  )
where

import qualified CompactNotation as C
import CompactUnfold (UsedNames, isCoreCompactHead, preparedUnfoldUsedNames, protectPreparedBinder, unfoldPreparedHead)
import Control.Monad (when)
import Control.Monad.State.Strict (StateT, evalStateT, get, put)
import Control.Monad.Trans.Class (lift)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IntMap
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB

formalNodeLimit :: Int
formalNodeLimit = 25000

formalByteLimit :: Int
formalByteLimit = 1024 * 1024

data FormalFormat = FormalHaskell | FormalLatex

data OutputState = OutputState
  { outputBuilder :: TB.Builder,
    outputNodes :: Int,
    outputBytes :: Int,
    outputUsedNames :: UsedNames
  }

type Output = StateT OutputState (Either String)

formalHaskellWithEnvironment :: C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> Either String String
formalHaskellWithEnvironment = formalOutput FormalHaskell

formalLatexWithEnvironment :: C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> Either String String
formalLatexWithEnvironment = formalOutput FormalLatex

formalOutput :: FormalFormat -> C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> Either String String
formalOutput format environment checker compact = do
  when (minimumFormalNodes environment checker compact > formalNodeLimit) (Left nodeLimitMessage)
  (checker1, resolvedEnvironment) <- C.resolvePreparedEnvironmentTypes checker
  (checker2, resolvedCompact) <- C.resolvePreparedExpressionTypes checker1 compact
  let initial =
        OutputState
          { outputBuilder = mempty,
            outputNodes = 0,
            outputBytes = 0,
            outputUsedNames = preparedUnfoldUsedNames resolvedEnvironment resolvedCompact
          }
  final <- evalStateT (renderExpression format resolvedEnvironment checker2 resolvedCompact >> get) initial
  Right (TL.unpack (TB.toLazyText (outputBuilder final)))

nodeLimitMessage :: String
nodeLimitMessage = "Formal result exceeds the 25,000-node output limit."

byteLimitMessage :: String
byteLimitMessage = "Formal result exceeds the 1 MiB output limit."

emit :: String -> Output ()
emit chunk = do
  state <- get
  let bytes = BS.length (TE.encodeUtf8 (T.pack chunk))
      nextBytes = outputBytes state + bytes
  when (nextBytes > formalByteLimit) (lift (Left byteLimitMessage))
  put state {outputBuilder = outputBuilder state <> TB.fromString chunk, outputBytes = nextBytes}

semanticNode :: Output ()
semanticNode = do
  state <- get
  let nextNodes = outputNodes state + 1
  when (nextNodes > formalNodeLimit) (lift (Left nodeLimitMessage))
  put state {outputNodes = nextNodes}

renderExpression :: FormalFormat -> C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> Output ()
renderExpression format environment checker compact
  | not (isCoreCompactHead compact) = do
      when (nativeLowerBound compact > formalNodeLimit) (lift (Left nodeLimitMessage))
      state <- get
      let (unfolded, used) = unfoldPreparedHead environment checker compact (outputUsedNames state)
      when (unfolded == compact) (lift (Left "Compact expression did not unfold to formal core syntax."))
      put state {outputUsedNames = used}
      renderExpression format environment checker unfolded
  | otherwise =
      case compact of
        C.Var name ty -> renderVariable format name ty
        C.Con name ty -> renderConstant format name ty
        C.Eq left right -> renderBinaryExpression format environment checker "Eq" "\\fEq" left right
        C.FunApp function argument -> renderBinaryExpression format environment checker "FunApp" "\\fFunApp" function argument
        C.FunAbs binder body -> renderBinderExpression format environment checker "FunAbs" "\\fFunAbs" binder body
        C.DefDes binder body -> renderBinderExpression format environment checker "DefDes" "\\fDefDes" binder body
        C.OrdPair left right -> renderBinaryExpression format environment checker "OrdPair" "\\fOrdPair" left right
        _ -> lift (Left "Compact expression did not unfold to formal core syntax.")

renderVariable :: FormalFormat -> String -> C.Type -> Output ()
renderVariable format name ty = do
  semanticNode
  case format of
    FormalHaskell -> do
      emit ("Var " ++ show name ++ " ")
      renderHaskellTypeArgument ty
    FormalLatex -> do
      emit ("\\fVar {" ++ nameToLatex name ++ "} {")
      renderType FormalLatex ty
      emit "}"

renderConstant :: FormalFormat -> String -> C.Type -> Output ()
renderConstant format name ty = do
  semanticNode
  case format of
    FormalHaskell -> do
      emit ("Con " ++ show name ++ " ")
      renderHaskellTypeArgument ty
    FormalLatex -> do
      emit ("\\fCon {" ++ nameToLatex name ++ "} {")
      renderType FormalLatex ty
      emit "}"

renderBinaryExpression :: FormalFormat -> C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> String -> String -> C.Expr -> C.Expr -> Output ()
renderBinaryExpression format environment checker haskellName latexName left right = do
  semanticNode
  case format of
    FormalHaskell -> do
      emit (haskellName ++ " (")
      renderExpression format environment checker left
      emit ") ("
      renderExpression format environment checker right
      emit ")"
    FormalLatex -> do
      emit (latexName ++ " {")
      renderExpression format environment checker left
      emit "} {"
      renderExpression format environment checker right
      emit "}"

renderBinderExpression :: FormalFormat -> C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> String -> String -> C.Expr -> C.Expr -> Output ()
renderBinderExpression format environment checker haskellName latexName binder body = do
  state <- get
  let (safeBinder, safeBody, used) = protectPreparedBinder environment binder body (outputUsedNames state)
  put state {outputUsedNames = used}
  case safeBinder of
    C.Var name ty -> do
      semanticNode
      semanticNode
      case format of
        FormalHaskell -> do
          emit (haskellName ++ " (Var " ++ show name ++ " ")
          renderHaskellTypeArgument ty
          emit ") ("
          renderExpression format environment checker safeBody
          emit ")"
        FormalLatex -> do
          emit (latexName ++ " {" ++ nameToLatex name ++ "} {")
          renderType FormalLatex ty
          emit "} {"
          renderExpression format environment checker safeBody
          emit "}"
    _ -> lift (Left "Expected a compact variable in formal binder position.")

renderHaskellTypeArgument :: C.Type -> Output ()
renderHaskellTypeArgument ty =
  case unwrapResolved ty of
    C.BoolTy -> renderType FormalHaskell ty
    _ -> emit "(" >> renderType FormalHaskell ty >> emit ")"

renderType :: FormalFormat -> C.Type -> Output ()
renderType format ty = do
  semanticNode
  case unwrapResolved ty of
    C.BoolTy -> emit (case format of FormalHaskell -> "BoolTy"; FormalLatex -> "\\fBoolTy")
    C.BaseTy name ->
      emit
        ( case format of
            FormalHaskell -> "BaseTy " ++ show name
            FormalLatex -> "\\fBaseTy {" ++ nameToLatex name ++ "}"
        )
    C.FunTy domain codomain -> renderBinaryType format "FunTy" "\\fFunTy" domain codomain
    C.ProdTy left right -> renderBinaryType format "ProdTy" "\\fProdTy" left right
    C.SetTy element -> renderBinaryType format "FunTy" "\\fFunTy" element C.BoolTy
    C.TupleTy [] -> lift (Left C.tupleTypeErrorMessage)
    C.TupleTy [component] -> renderType format component
    C.TupleTy (component : rest) -> renderBinaryType format "ProdTy" "\\fProdTy" component (C.TupleTy rest)
    C.TyAliasRef name -> lift (Left ("Unresolved type alias reference: " ++ name))
    C.ResolvedTy _ body -> renderType format body

renderBinaryType :: FormalFormat -> String -> String -> C.Type -> C.Type -> Output ()
renderBinaryType format haskellName latexName left right =
  case format of
    FormalHaskell -> do
      emit (haskellName ++ " ")
      renderHaskellTypeArgument left
      emit " "
      renderHaskellTypeArgument right
    FormalLatex -> do
      emit (latexName ++ " {")
      renderType format left
      emit "} {"
      renderType format right
      emit "}"

unwrapResolved :: C.Type -> C.Type
unwrapResolved (C.ResolvedTy _ body) = body
unwrapResolved ty = ty

nameToLatex :: String -> String
nameToLatex name =
  case break (== '_') name of
    (base, "") -> "\\mathbf{" ++ base ++ "}"
    (base, _ : suffix) -> "\\mathbf{" ++ base ++ "}_{" ++ concatMap escapeSubscriptChar suffix ++ "}"

escapeSubscriptChar :: Char -> String
escapeSubscriptChar '_' = "\\_"
escapeSubscriptChar character = [character]

minimumFormalNodes :: C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> C.Expr -> Int
minimumFormalNodes environment checker root = estimateExpression typeSizes context estimates root
  where
    context = C.typeCheckerTypeContext checker
    typeSizes = canonicalTypeSizes context
    estimates =
      foldl'
        (\known name ->
          case C.lookupPreparedAlias name environment of
            Nothing -> known
            Just body -> Map.insert name (estimateExpression typeSizes context known body) known)
        Map.empty
        (C.preparedAliasTopologicalOrder environment)

estimateExpression :: Map.Map C.TypeId Int -> C.TypeContext -> Map.Map String Int -> C.Expr -> Int
estimateExpression typeSizes context aliases expr =
  case expr of
    C.AliasRef name -> Map.findWithDefault 1 name aliases
    C.Var _ ty -> addSaturated 1 (sourceTypeSize ty)
    C.Con _ ty -> addSaturated 1 (sourceTypeSize ty)
    C.Eq left right -> core [left, right]
    C.FunApp function argument -> core [function, argument]
    C.FunAbs binder body -> core [binder, body]
    C.DefDes binder body -> core [binder, body]
    C.OrdPair left right -> core [left, right]
    _ -> max 1 (sumSaturated (map estimate (C.directCompactChildren expr)))
  where
    estimate = estimateExpression typeSizes context aliases
    core children = addSaturated 1 (sumSaturated (map estimate children))
    sourceTypeSize ty =
      case C.resolveTypeCanonical context ty of
        Left _ -> 1
        Right (_, typeId) -> Map.findWithDefault 1 typeId typeSizes

canonicalTypeSizes :: C.TypeContext -> Map.Map C.TypeId Int
canonicalTypeSizes context =
  IntMap.foldlWithKey' addNode Map.empty (C.typeNodesById context)
  where
    addNode sizes identifier node =
      let size =
            case node of
              C.CanonBool -> 1
              C.CanonBase _ -> 1
              C.CanonFun domain codomain -> addSaturated 1 (addSaturated (lookupSize sizes domain) (lookupSize sizes codomain))
              C.CanonProd left right -> addSaturated 1 (addSaturated (lookupSize sizes left) (lookupSize sizes right))
       in Map.insert (C.TypeId identifier) size sizes
    lookupSize sizes typeId = Map.findWithDefault 1 typeId sizes

sumSaturated :: [Int] -> Int
sumSaturated = foldl' addSaturated 0

addSaturated :: Int -> Int -> Int
addSaturated left right = min (formalNodeLimit + 1) (left + right)

nativeLowerBound :: C.Expr -> Int
nativeLowerBound expr =
  case expr of
    C.FinSetPC size _ -> size
    C.FinSet elements -> length elements
    C.Tuple elements -> length elements
    C.DISTINCT elements -> length elements
    C.List elements -> length elements
    _ -> 1
