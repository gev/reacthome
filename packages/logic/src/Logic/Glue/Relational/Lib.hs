module Logic.Glue.Relational.Lib (relational) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Relational.Lib.All (allGoals)
import Logic.Glue.Relational.Lib.Any (anyGoal)
import Logic.Glue.Relational.Lib.Different (different)
import Logic.Glue.Relational.Lib.Equal (equal)
import Logic.Glue.Relational.Lib.Position (position)
import Logic.Glue.Relational.Lib.Var (var)
import Logic.Glue.Relational.Lib.Wildcard (wildcard)

relational :: ModuleInfo Eval
relational =
    nativeModule
        "logic.glue.relational"
        [ ("var", var)
        , ("_", wildcard)
        , ("position", position)
        , ("equal", equal)
        , ("different", different)
        , ("all", allGoals)
        , ("any", anyGoal)
        ]
