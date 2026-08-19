module CompactEquivalence
  ( ComparableValue (..),
    valuesPresentIdenticalPrepared,
  )
where

import qualified CompactNotation as C
import CompactUnfold (isCoreCompactHead, oneStepExceedsLimit, preparedUnfoldUsedNames, protectPreparedBinder, unfoldPreparedHead)
import Control.Monad.State.Strict (StateT, evalStateT, get, modify')
import Control.Monad.Trans.Class (lift)
import qualified Data.Set as Set

data ComparableValue
  = CExpr C.Expr
  | CType C.Type

data ComparisonState = ComparisonState
  { comparedAliases :: Set.Set (String, String)
  }

type BoundPair = ((String, C.TypeId), (String, C.TypeId))

valuesPresentIdenticalPrepared ::
  C.PreparedAliasEnvironment ->
  C.PreparedTypeChecker ->
  ComparableValue ->
  ComparableValue ->
  Either String Bool
valuesPresentIdenticalPrepared environment checker left right =
  do
    (checker1, checkedLeft) <- checkValue checker left
    (checker2, checkedRight) <- checkValue checker1 right
    case (checkedLeft, checkedRight) of
      (Left leftExpr, Left rightExpr) -> do
        (checker3, resolvedEnvironment) <- C.resolvePreparedEnvironmentTypes checker2
        (checker4, resolvedLeft) <- C.resolvePreparedExpressionTypes checker3 leftExpr
        (checker5, resolvedRight) <- C.resolvePreparedExpressionTypes checker4 rightExpr
        evalStateT
          (compareExpressions resolvedEnvironment checker5 [] resolvedLeft resolvedRight)
          (ComparisonState Set.empty)
      (Right leftType, Right rightType) -> Right (leftType == rightType)
      _ -> Right False
  where
    typeResult (Left err) = Left (C.typeCheckErrorMessage err)
    typeResult (Right typeId) = Right typeId
    checkValue current (CExpr expr) = do
      let (current', result) = C.typeCheckPrepared current expr
      _ <- typeResult result
      Right (current', Left expr)
    checkValue current (CType ty) = do
      (context, typeId) <- C.resolveTypeCanonical (C.typeCheckerTypeContext current) ty
      Right (current {C.typeCheckerTypeContext = context}, Right typeId)

compareExpressions :: C.PreparedAliasEnvironment -> C.PreparedTypeChecker -> [BoundPair] -> C.Expr -> C.Expr -> StateT ComparisonState (Either String) Bool
compareExpressions environment checker bound left right =
  case (left, right) of
    (C.AliasRef leftName, C.AliasRef rightName)
      | leftName == rightName -> pure True
      | otherwise -> compareAliasPair leftName rightName
    (C.AliasRef leftName, _) ->
      case C.lookupPreparedAlias leftName environment of
        Nothing -> pure False
        Just body -> compareExpressions environment checker bound body right
    (_, C.AliasRef rightName) ->
      case C.lookupPreparedAlias rightName environment of
        Nothing -> pure False
        Just body -> compareExpressions environment checker bound left body
    _
      | left == right -> pure True
      | not (isCoreCompactHead left) -> do
          unfolded <- unfoldHead left
          compareExpressions environment checker bound unfolded right
      | not (isCoreCompactHead right) -> do
          unfolded <- unfoldHead right
          compareExpressions environment checker bound left unfolded
      | otherwise -> compareCore left right
  where
    compareAliasPair leftName rightName = do
      state <- get
      let key = (leftName, rightName)
      if key `Set.member` comparedAliases state
        then pure True
        else
          case (C.lookupPreparedAlias leftName environment, C.lookupPreparedAlias rightName environment) of
            (Just leftBody, Just rightBody) -> do
              identical <- compareExpressions environment checker bound leftBody rightBody
              if identical
                then modify' (\current -> current {comparedAliases = Set.insert key (comparedAliases current)}) >> pure True
                else pure False
            _ -> pure False

    unfoldHead expr
      | oneStepExceedsLimit expr = lift (Left "Comparison requires a one-step expansion exceeding the 25,000-node limit.")
      | otherwise = pure (fst (unfoldPreparedHead environment checker expr (preparedUnfoldUsedNames environment expr)))

    compareCore leftCore rightCore =
      case (leftCore, rightCore) of
        (C.Var leftName leftType, C.Var rightName rightType) ->
          pure
            ( typeId leftType == typeId rightType
                && case (boundIndex True leftName (typeId leftType), boundIndex False rightName (typeId rightType)) of
                  (Nothing, Nothing) -> leftName == rightName
                  (Just leftIndex, Just rightIndex) -> leftIndex == rightIndex
                  _ -> False
            )
        (C.Con leftName leftType, C.Con rightName rightType) ->
          pure (leftName == rightName && typeId leftType == typeId rightType)
        (C.Eq leftA leftB, C.Eq rightA rightB) -> both leftA rightA leftB rightB
        (C.FunApp leftFunction leftArgument, C.FunApp rightFunction rightArgument) ->
          both leftFunction rightFunction leftArgument rightArgument
        (C.FunAbs leftBinder leftBody, C.FunAbs rightBinder rightBody) ->
          bindAndCompare leftBinder leftBody rightBinder rightBody
        (C.DefDes leftBinder leftBody, C.DefDes rightBinder rightBody) ->
          bindAndCompare leftBinder leftBody rightBinder rightBody
        (C.OrdPair leftA leftB, C.OrdPair rightA rightB) -> both leftA rightA leftB rightB
        _ -> pure False

    both leftA rightA leftB rightB = do
      first <- compareExpressions environment checker bound leftA rightA
      if first then compareExpressions environment checker bound leftB rightB else pure False

    bindAndCompare leftBinder leftBody rightBinder rightBody =
      let (safeLeftBinder, safeLeftBody, _) =
            protectPreparedBinder environment leftBinder leftBody (preparedUnfoldUsedNames environment (C.FunAbs leftBinder leftBody))
          (safeRightBinder, safeRightBody, _) =
            protectPreparedBinder environment rightBinder rightBody (preparedUnfoldUsedNames environment (C.FunAbs rightBinder rightBody))
       in case (safeLeftBinder, safeRightBinder) of
            (C.Var leftName leftType, C.Var rightName rightType)
              | typeId leftType == typeId rightType ->
                  compareExpressions
                    environment
                    checker
                    (((leftName, typeId leftType), (rightName, typeId rightType)) : bound)
                    safeLeftBody
                    safeRightBody
            _ -> pure False

    typeId (C.ResolvedTy identifier _) = C.TypeId identifier
    typeId ty =
      case C.resolveTypeCanonical (C.typeCheckerTypeContext checker) ty of
        Right (_, identifier) -> identifier
        Left _ -> C.TypeId (-1)

    boundIndex useLeft name identifier = findIndex 0 bound
      where
        findIndex _ [] = Nothing
        findIndex index (pair : rest) =
          let target = if useLeft then fst pair else snd pair
           in if target == (name, identifier) then Just index else findIndex (index + 1) rest
