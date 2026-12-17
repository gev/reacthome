module Logic.Glue.Lib.Prolog.Solve (solve) where

import Data.List (nub)
import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, answerObject, bad, expectGoal, expectProgram, termList)
import Logic.Prolog.Program (Program (..))
import Logic.Prolog.Solver qualified as Solver
import Logic.Prolog.Term (Term (Var))

-- | Run the resolver and return one Glue object per successful substitution,
-- projected to an explicit list of query variables.
solve :: GlueIR
solve = NativeFunc $ \programValue -> pure $ NativeFunc $ \goalsValue -> pure $ NativeFunc $ \projectionValue -> do
    Program clauses <- expectProgram "solve program" programValue
    goals <- case goalsValue of
        List values -> mapM (expectGoal "solve goals") values
        got -> bad ["solve goals as a Glue list"] got
    projectedTerms <- termList "solve projection" projectionValue
    variables <- nub <$> mapM projectVariable projectedTerms
    let substitutions = Solver.solve (Program clauses) goals
    pure $ List (map (answerObject variables) substitutions)
  where
    projectVariable (Var variable) = pure variable
    projectVariable _ = bad ["solve projection containing only variables"] (String "<non-variable logic term>")
