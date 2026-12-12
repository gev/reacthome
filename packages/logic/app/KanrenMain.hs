module KanrenMain (main) where

import Data.List (intercalate)
import Logic.Kanren (Term (..))
import Logic.Kanren.Einstein
    ( EinsteinSymbol (..)
    , solveEinstein
    , solveWaterDrinkerAndZebraOwner
    )

main :: IO ()
main = do
    putStrLn "Kanren: solution(Houses)"
    case solveEinstein of
        [] -> putStrLn "  No solution."
        answers -> mapM_ printHouse (concatMap logicList answers)

    putStrLn "Kanren: water drinker and zebra owner"
    case solveWaterDrinkerAndZebraOwner of
        [] -> putStrLn "  No solution."
        answers -> mapM_ printAnswer answers

printHouse :: Term EinsteinSymbol -> IO ()
printHouse (KStruct House fields) =
    putStrLn ("  " <> intercalate ", " (map render fields))
printHouse unexpected = putStrLn ("  Unexpected term: " <> show unexpected)

printAnswer :: Term EinsteinSymbol -> IO ()
printAnswer (KStruct Answer [waterDrinker, zebraOwner]) = do
    putStrLn ("  WaterDrinker = " <> render waterDrinker)
    putStrLn ("  ZebraOwner = " <> render zebraOwner)
printAnswer unexpected = putStrLn ("  Unexpected answer: " <> show unexpected)

logicList :: Term EinsteinSymbol -> [Term EinsteinSymbol]
logicList (KAtom Nil) = []
logicList (KStruct Cons [headValue, tailValue]) = headValue : logicList tailValue
logicList unexpected = [unexpected]

render :: Term EinsteinSymbol -> String
render (KAtom value) = renderSymbol value
render other = show other

renderSymbol :: EinsteinSymbol -> String
renderSymbol value =
    case value of
        BlueMaster -> "blue_master"
        PallMall -> "pall_mall"
        other -> lowerFirst (show other)

lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (character : rest) = toLower character : rest
  where
    toLower c
        | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + fromEnum 'a' - fromEnum 'A')
        | otherwise = c
