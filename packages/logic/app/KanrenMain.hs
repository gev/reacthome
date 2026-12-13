module KanrenMain (main) where

import Glue.Lib.Builtin (builtin)
import GlueRunner (runGlueFile)
import Logic.Glue.Kanren.Lib (kanren)
import Logic.Glue.Relational.Lib (relational)

main :: IO ()
main = do
    putStrLn "Kanren backend, relations defined in Glue:"
    runGlueFile "einstein-kanren.glue" [relational, kanren, builtin]
