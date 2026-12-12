module GlueMain (main) where

import Data.Text.IO qualified as TIO
import System.Directory (doesFileExist)
import Glue.Compile (compile)
import Glue.Eval (Eval, eval, runEvalSimple)
import Glue.IR (IR)
import Glue.Lib.Builtin (builtin)
import Glue.Module (envFromModules)
import Glue.Parse (parseGlue)
import Logic.Glue.Lib (logic)
import Paths_logic (getDataFileName)

main :: IO ()
main = do
    installedSourcePath <- getDataFileName "einstein.glue"
    sourcePath <- firstExisting [installedSourcePath, "packages/logic/einstein.glue", "einstein.glue"]
    source <- TIO.readFile sourcePath
    case parseGlue source of
        Left parseError -> fail $ "Could not parse Einstein Glue program: " <> show parseError
        Right ast -> do
            let expression = compile ast :: IR Eval
                environment = envFromModules [logic, builtin]
            result <- runEvalSimple (eval expression) environment
            case result of
                Left runtimeError -> fail $ "Could not evaluate Einstein Glue program: " <> show runtimeError
                Right (value, _) -> print value

firstExisting :: [FilePath] -> IO FilePath
firstExisting [] = fail "Could not find einstein.glue"
firstExisting (path : rest) = do
    exists <- doesFileExist path
    if exists then pure path else firstExisting rest
