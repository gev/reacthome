{-# LANGUAGE TypeApplications #-}

{- | Shared values exchanged between Glue and the relational backends.

Glue constructs a small goal tree. The backends interpret that tree using
their own search and unification engines; puzzle relations live in Glue.
-}
module Logic.Glue.Relational.Types
    ( GlueIR
    , LogicAtom (..)
    , RelValue (..)
    , TermRef (..)
    , GoalExpr (..)
    , Projection (..)
    , wrap
    , expectValue
    , expectTerm
    , expectGoal
    , expectTerms
    , expectGoals
    , expectProjection
    , projectionVariables
    , projectionIsFlat
    , symbolArgument
    , bad
    ) where

import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..), extractValue, hostValue)
import Kanren.Core (Logical)
type GlueIR = IR Eval

-- | The typedKanren bridge needs one statically typed carrier for Glue atoms.
-- Its payload is opaque text; it has no knowledge of the puzzle's vocabulary.
newtype LogicAtom = LogicAtom Text
    deriving stock (Eq, Ord, Show)

instance Logical LogicAtom

data TermRef
    = VariableRef Int Text
    | ValueRef Text
    deriving stock (Eq, Ord, Show)

data GoalExpr
    = EqualExpr TermRef TermRef
    | DifferentExpr TermRef TermRef
    | ConjunctionExpr [GoalExpr]
    | DisjunctionExpr [GoalExpr]
    deriving stock (Eq, Show)

data Projection
    = ProjectionTerm TermRef
    | ProjectionList [Projection]
    deriving stock (Eq, Show)

data RelValue = TermValue TermRef | GoalValue GoalExpr
    deriving stock (Show)

wrap :: RelValue -> GlueIR
wrap = NativeValue . hostValue

expectValue :: Text -> GlueIR -> Eval RelValue
expectValue label = \case
    NativeValue value -> case extractValue @RelValue value of
        Just result -> pure result
        Nothing -> bad [label <> " created by relational bindings"] (NativeValue value)
    got -> bad [label <> " created by relational bindings"] got

expectTerm :: Text -> GlueIR -> Eval TermRef
expectTerm label value = expectValue label value >>= \case
    TermValue term -> pure term
    _ -> bad [label <> " must be a relational term"] value

expectGoal :: Text -> GlueIR -> Eval GoalExpr
expectGoal label value = expectValue label value >>= \case
    GoalValue goal -> pure goal
    _ -> bad [label <> " must be a relational goal"] value

expectTerms :: Text -> GlueIR -> Eval [TermRef]
expectTerms label = \case
    List values -> mapM (expectTerm label) values
    got -> bad [label <> " as a Glue list"] got

expectGoals :: Text -> GlueIR -> Eval [GoalExpr]
expectGoals label = \case
    List values -> mapM (expectGoal label) values
    got -> bad [label <> " as a Glue list"] got

expectProjection :: Text -> GlueIR -> Eval Projection
expectProjection label = \case
    List values -> ProjectionList <$> mapM parseProjection values
    got -> bad [label <> " as a nested Glue list of logic variables"] got
  where
    parseProjection (List values) = ProjectionList <$> mapM parseProjection values
    parseProjection value = do
        term <- expectTerm label value
        case term of
            variable@(VariableRef _ _) -> pure (ProjectionTerm variable)
            _ -> bad [label <> " containing only logic variables"] value

projectionVariables :: Projection -> [TermRef]
projectionVariables = \case
    ProjectionTerm variable -> [variable]
    ProjectionList values -> concatMap projectionVariables values

projectionIsFlat :: Projection -> Bool
projectionIsFlat (ProjectionList values) =
    all isVariable values
  where
    isVariable ProjectionTerm{} = True
    isVariable ProjectionList{} = False
projectionIsFlat _ = False

symbolArgument :: Text -> GlueIR -> Eval Text
symbolArgument _ (Symbol value) = pure value
symbolArgument _ (String value) = pure value
symbolArgument label got = bad [label <> " as a Glue symbol or string"] got

bad :: [Text] -> GlueIR -> Eval a
bad expected got =
    throwError $ wrongArgumentType (expected <> ["received: " <> T.pack (show got)])
