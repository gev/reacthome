module Main (main) where

import qualified GlueMain
import qualified KanrenMain
import qualified PrologMain

main :: IO ()
main = do
    putStrLn "=== Haskell Prolog kernel ==="
    PrologMain.main
    putStrLn ""
    putStrLn "=== Kanren relational kernel ==="
    KanrenMain.main
    putStrLn ""
    putStrLn "=== Glue program ==="
    GlueMain.main
