{-# LANGUAGE TypeApplications #-}

{- | Shared, opaque payload types and argument decoders for Glue bindings.

The public Glue module exposes constructors as callable values. Values made
by those functions are packed into NativeValue and are only unpacked by the
other bindings in this package.
-}
module Logic.Glue.Lib.Types (
    GlueIR,
    LogicValue (..),
    wrap,
    bad,
    expectLogicValue,
    expectTerm,
    expectPredicate,
    expectGoal,
    expectClause,
    expectProgram,
    symbolArgument,
    termList,
    goalList,
    clauseList,
    answerObject,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval, throwError)
import Glue.Eval.Exception (wrongArgumentType)
import Glue.IR (IR (..), extractValue, hostValue)
import Logic.Clause (Clause)
import Logic.Goal (Goal)
import Logic.Predicate (Predicate (..))
import Logic.Program (Program)
import Logic.Substitution (Substitution, reify)
import Logic.Term (Term (..))
import Logic.Variable (Variable (..))

type GlueIR = IR Eval

-- | Concrete, typed payloads that the Glue script can compose but not inspect.
data LogicValue
    = LogicTermValue (Term Text)
    | LogicPredicateValue (Predicate Text)
    | LogicGoalValue (Goal Text)
    | LogicClauseValue (Clause Text)
    | LogicProgramValue (Program Text)

wrap :: LogicValue -> GlueIR
wrap = NativeValue . hostValue

expectLogicValue :: Text -> GlueIR -> Eval LogicValue
expectLogicValue label = \case
    NativeValue value -> case extractValue @LogicValue value of
        Just result -> pure result
        Nothing -> bad [label <> " created by the logic module"] (NativeValue value)
    got -> bad [label <> " created by the logic module"] got

expectTerm :: Text -> GlueIR -> Eval (Term Text)
expectTerm label value = expectLogicValue label value >>= \case
    LogicTermValue term -> pure term
    _ -> bad [label <> " must be a logic term"] value

expectPredicate :: Text -> GlueIR -> Eval (Predicate Text)
expectPredicate label value = expectLogicValue label value >>= \case
    LogicPredicateValue predicateValue -> pure predicateValue
    _ -> bad [label <> " must be a logic predicate"] value

expectGoal :: Text -> GlueIR -> Eval (Goal Text)
expectGoal label value = expectLogicValue label value >>= \case
    LogicGoalValue goal -> pure goal
    _ -> bad [label <> " must be a logic goal"] value

expectClause :: Text -> GlueIR -> Eval (Clause Text)
expectClause label value = expectLogicValue label value >>= \case
    LogicClauseValue clause -> pure clause
    _ -> bad [label <> " must be a logic clause"] value

expectProgram :: Text -> GlueIR -> Eval (Program Text)
expectProgram label value = expectLogicValue label value >>= \case
    LogicProgramValue value' -> pure value'
    _ -> bad [label <> " must be a logic program"] value

symbolArgument :: Text -> GlueIR -> Eval Text
symbolArgument _ (Symbol value) = pure value
symbolArgument _ (String value) = pure value
symbolArgument label got = bad [label <> " as quoted Symbol or String"] got

termList :: Text -> GlueIR -> Eval [Term Text]
termList label = \case
    List values -> mapM (expectTerm label) values
    got -> bad [label <> " as a Glue list"] got

goalList :: Text -> GlueIR -> Eval [Goal Text]
goalList label = \case
    List values -> mapM (expectGoal label) values
    got -> bad [label <> " as a Glue list"] got

clauseList :: Text -> GlueIR -> Eval [Clause Text]
clauseList label = \case
    List values -> mapM (expectClause label) values
    got -> bad [label <> " as a Glue list"] got

-- | Convert one successful query substitution to a Glue object keyed by the
-- source names of its query variables.
answerObject :: [Variable] -> Substitution Text -> GlueIR
answerObject variables substitution =
    Object . Map.fromList $ map binding variables
  where
    binding variable@(NamedVariable name) =
        (T.pack name, termToIR $ reify (Var variable) substitution)
    binding variable@(FreshVariable index) =
        ("_" <> T.pack (show index), termToIR $ reify (Var variable) substitution)

termToIR :: Term Text -> GlueIR
termToIR = \case
    Var (NamedVariable name) -> Symbol ("?" <> T.pack name)
    Var (FreshVariable index) -> Symbol ("?_" <> T.pack (show index))
    Atom name -> Symbol name
    Struct name arguments -> List (Symbol name : map termToIR arguments)

bad :: [Text] -> GlueIR -> Eval a
bad expected got =
    throwError $ wrongArgumentType (expected <> ["received: " <> T.pack (show got)])
