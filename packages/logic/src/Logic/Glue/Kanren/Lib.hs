module Logic.Glue.Kanren.Lib (kanren) where

import Glue.Eval (Eval)
import Glue.Module (ModuleInfo, nativeModule)
import Logic.Glue.Kanren.Lib.Solve (solve)

kanren :: ModuleInfo Eval
kanren =
    nativeModule
        "logic.glue.kanren"
        [("solve", solve)]
