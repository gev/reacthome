module GlueMain (main) where

import Glue.Lib.Builtin (builtin)
import Logic.Glue.Lib (logic)
import GlueRunner (runGlueFile)

main :: IO ()
main = runGlueFile "einstein-prolog.glue" [logic, builtin]
