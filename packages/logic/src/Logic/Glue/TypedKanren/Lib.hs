module Logic.Glue.TypedKanren.Lib (typedKanren) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.TypedKanren.Lib.Solve (solve)

typedKanren :: ModuleInfo Eval
typedKanren =
    nativeModule
        "logic.glue.typed_kanren"
        [("solve", solve)]
