module Logic.Glue.Lib.Prolog.Program (program) where


import Glue.IR (IR (..))
import Logic.Glue.Lib.Prolog.Types (GlueIR, LogicValue (..), bad, expectClause, wrap)
import Logic.Prolog.Program qualified as Program

-- | Assemble a reusable logic program from a Glue list of clauses.
program :: GlueIR
program = NativeFunc $ \value -> do
    clauses <- case value of
        List values -> mapM (expectClause "program clauses") values
        got -> bad ["program as a Glue list of clauses"] got
    pure $ wrap $ LogicProgramValue (Program.program clauses)
