{- | Aggregate the per-function Glue bindings into one native module.

Each public Glue function has its own module, matching the layout of
@Glue.Lib.List@ and the other standard Glue libraries.
-}
module Logic.Glue.Lib (logic) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Lib.Atom (atom)
import Logic.Glue.Lib.Call (call)
import Logic.Glue.Lib.Equal (equal)
import Logic.Glue.Lib.Fact (fact)
import Logic.Glue.Lib.Predicate (predicate)
import Logic.Glue.Lib.Program (program)
import Logic.Glue.Lib.Rule (rule)
import Logic.Glue.Lib.Solve (solve)
import Logic.Glue.Lib.Struct (struct)
import Logic.Glue.Lib.Symbols (symbols)
import Logic.Glue.Lib.Var (var)
import Logic.Glue.Lib.Wildcard (wildcard)

-- | All core logic constructors and the solver entry point.
logic :: ModuleInfo Eval
logic =
    nativeModule
        "logic.glue.lib"
        [ ("var", var)
        , ("_", wildcard)
        , ("atom", atom)
        , ("struct", struct)
        , ("symbols", symbols)
        , ("predicate", predicate)
        , ("call", call)
        , ("equal", equal)
        , ("fact", fact)
        , ("rule", rule)
        , ("program", program)
        , ("solve", solve)
        ]
