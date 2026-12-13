module Main (main) where

import qualified GlueMain
import qualified KanrenMain
import qualified TypedKanrenMain

main :: IO ()
main = do
    putStrLn "=== Prolog engine with Glue relations ==="
    GlueMain.main
    putStrLn ""
    putStrLn "=== Kanren engine with Glue relations ==="
    KanrenMain.main
    putStrLn ""
    putStrLn "=== typedKanren engine with Glue relations ==="
    TypedKanrenMain.main
