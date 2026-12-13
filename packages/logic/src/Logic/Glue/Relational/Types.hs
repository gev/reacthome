{-# LANGUAGE TypeApplications #-}

{- | Shared values exchanged between Glue and the relational backends.

Glue constructs a small goal tree. The backends interpret that tree using
their own search and unification engines; puzzle relations live in Glue.
-}
module Logic.Glue.Relational.Types
    ( GlueIR
    , RelValue (..)
    , TermRef (..)
    , GoalExpr (..)
    , wrap
    , expectValue
    , expectTerm
    , expectGoal
    , expectTerms
    , expectGoals
    , symbolArgument
    , bad
    ) where

import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..), extractValue, hostValue)
import Logic.Relational.Position (HousePosition)

type GlueIR = IR Eval

data TermRef
    = VariableRef Int Text
    | PositionRef HousePosition
    deriving stock (Eq, Ord, Show)

data GoalExpr
    = EqualExpr TermRef TermRef
    | DifferentExpr TermRef TermRef
    | ConjunctionExpr [GoalExpr]
    | DisjunctionExpr [GoalExpr]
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

symbolArgument :: Text -> GlueIR -> Eval Text
symbolArgument _ (Symbol value) = pure value
symbolArgument _ (String value) = pure value
symbolArgument label got = bad [label <> " as a Glue symbol or string"] got

bad :: [Text] -> GlueIR -> Eval a
bad expected got =
    throwError $ wrongArgumentType (expected <> ["received: " <> T.pack (show got)])
