module TypedKanrenMain (main) where

import Glue.Lib.Builtin (builtin)
import GlueRunner (runGlueFile)
import Logic.Glue.Relational.Lib (relational)
import Logic.Glue.TypedKanren.Lib (typedKanren)

main :: IO ()
main = do
    putStrLn "typedKanren backend, relations defined in Glue:"
    runGlueFile "einstein-typed-kanren.glue" [relational, typedKanren, builtin]
