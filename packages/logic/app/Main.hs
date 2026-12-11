module Main (main) where

import Logic
import Data.List (intercalate)

type Symbol = String

main :: IO ()
main =
    case solve einsteinProgram [call "solution" [v "Answer"]] of
        [] -> putStrLn "No solution found."
        substitution : _ -> do
            putStrLn "Einstein puzzle solution (left to right):"
            mapM_ printHouse (logicList (reify (v "Answer") substitution))

printHouse :: Term Symbol -> IO ()
printHouse (Struct "house" [color, nation, drink, smoke, pet]) =
    putStrLn $ "  " <> intercalate ", " (map render [color, nation, drink, smoke, pet])
printHouse other = putStrLn $ "  Unexpected house value: " <> show other

render :: Term Symbol -> String
render (Atom name) = name
render other = show other

einsteinProgram :: Program Symbol
einsteinProgram = program (libraryClauses <> [einsteinRule])

einsteinRule :: Clause Symbol
einsteinRule =
    rule
        (predicate "solution" [v "Houses"])
        [ call "permute" [colorValues, v "Colors"]
        , call "permute" [nationalityValues, v "Nationalities"]
        , call "zip2" [v "Colors", v "Nationalities", v "ColorAndNationRows"]
        -- The Brit lives in the red house.
        , call "member" [house [a "red", a "brit"], v "ColorAndNationRows"]
        -- The Norwegian lives in the first house.
        , call "first" [house [v "FirstHouseColor", a "norwegian"], v "ColorAndNationRows"]
        -- The Norwegian lives next to the blue house.
        , call "nextTo" [house [v "NorwegianHouseColor", a "norwegian"], house [a "blue", v "BlueHouseNation"], v "ColorAndNationRows"]
        -- The green house is immediately to the left of the white house.
        , call "leftOf" [house [a "green", v "GreenHouseNation"], house [a "white", v "WhiteHouseNation"], v "ColorAndNationRows"]
        , call "permute" [drinkValues, v "Drinks"]
        , call "zip3" [v "Colors", v "Nationalities", v "Drinks", v "ColorNationAndDrinkRows"]
        -- The owner of the green house drinks coffee.
        , call "member" [house [a "green", v "GreenHouseNationAfterZip", a "coffee"], v "ColorNationAndDrinkRows"]
        -- The Dane drinks tea.
        , call "member" [house [v "DaneHouseColor", a "dane", a "tea"], v "ColorNationAndDrinkRows"]
        -- The person in the middle house drinks milk.
        , call "third" [house [v "MiddleHouseColor", v "MiddleHouseNation", a "milk"], v "ColorNationAndDrinkRows"]
        , call "permute" [smokingValues, v "SmokingHabits"]
        , call "zip4" [v "Colors", v "Nationalities", v "Drinks", v "SmokingHabits", v "RowsThroughSmoking"]
        -- The owner of the yellow house smokes Dunhill.
        , call "member" [house [a "yellow", v "YellowHouseNation", v "YellowHouseDrink", a "dunhill"], v "RowsThroughSmoking"]
        -- The person who smokes Blue Master drinks beer.
        , call "member" [house [v "BlueMasterHouseColor", v "BlueMasterHouseNation", a "beer", a "blue-master"], v "RowsThroughSmoking"]
        -- The German smokes Prince.
        , call "member" [house [v "GermanHouseColor", a "german", v "GermanHouseDrink", a "prince"], v "RowsThroughSmoking"]
        , call "permute" [petValues, v "Pets"]
        , call "zip5" [v "Colors", v "Nationalities", v "Drinks", v "SmokingHabits", v "Pets", v "Houses"]
        -- The person who smokes Pall Mall keeps birds.
        , call "member" [house [v "PallMallHouseColor", v "PallMallHouseNation", v "PallMallHouseDrink", a "pall-mall", a "birds"], v "Houses"]
        -- The Swede keeps dogs.
        , call "member" [house [v "SwedeHouseColor", a "swede", v "SwedeHouseDrink", v "SwedeSmokingHabit", a "dogs"], v "Houses"]
        -- The person who smokes Blends lives next to the person who keeps cats.
        , call "nextTo" [house [v "BlendsHouseColor", v "BlendsHouseNation", v "BlendsHouseDrink", a "blends", v "BlendsHousePet"], house [v "CatsHouseColor", v "CatsHouseNation", v "CatsHouseDrink", v "CatsHouseSmoking", a "cats"], v "Houses"]
        -- The person who keeps horses lives next to the person who smokes Dunhill.
        , call "nextTo" [house [v "HorsesHouseColor", v "HorsesHouseNation", v "HorsesHouseDrink", v "HorsesHouseSmoking", a "horses"], house [v "DunhillHouseColor", v "DunhillHouseNation", v "DunhillHouseDrink", a "dunhill", v "DunhillHousePet"], v "Houses"]
        -- The person who drinks water lives next to the person who smokes Blends.
        , call "nextTo" [house [v "WaterHouseColor", v "WaterHouseNation", a "water", v "WaterHouseSmoking", v "WaterHousePet"], house [v "BlendsHouseColor2", v "BlendsHouseNation2", v "BlendsHouseDrink2", a "blends", v "BlendsHousePet2"], v "Houses"]
        ]

libraryClauses :: [Clause Symbol]
libraryClauses =
    [ fact (predicate "permute" [nil, nil])
    , rule
        (predicate "permute" [cons (v "InputHead") (v "InputTail"), cons (v "OutputHead") (v "OutputTail")])
        [ call "select" [v "OutputHead", cons (v "InputHead") (v "InputTail"), v "RemainingInput"]
        , call "permute" [v "RemainingInput", v "OutputTail"]
        ]
    , fact (predicate "select" [v "Selected", cons (v "Selected") (v "InputTail"), v "InputTail"])
    , rule
        (predicate "select" [v "Selected", cons (v "Head") (v "InputTail"), cons (v "Head") (v "OutputTail")])
        [call "select" [v "Selected", v "InputTail", v "OutputTail"]]
    , fact (predicate "member" [v "Element", cons (v "Element") (v "Tail")])
    , rule
        (predicate "member" [v "Element", cons (v "Head") (v "Tail")])
        [call "member" [v "Element", v "Tail"]]
    , fact (predicate "first" [v "First", cons (v "First") (v "Rest")])
    , fact (predicate "third" [v "Third", cons (v "First") (cons (v "Second") (cons (v "Third") (v "Rest")))])
    , fact (predicate "leftOf" [v "Left", v "Right", cons (v "Left") (cons (v "Right") (v "Rest"))])
    , rule
        (predicate "leftOf" [v "Left", v "Right", cons (v "Head") (v "Tail")])
        [call "leftOf" [v "Left", v "Right", v "Tail"]]
    , fact (predicate "nextTo" [v "First", v "Second", cons (v "First") (cons (v "Second") (v "Rest"))])
    , fact (predicate "nextTo" [v "First", v "Second", cons (v "Second") (cons (v "First") (v "Rest"))])
    , rule
        (predicate "nextTo" [v "First", v "Second", cons (v "Head") (v "Tail")])
        [call "nextTo" [v "First", v "Second", v "Tail"]]
    , fact (predicate "zip2" [nil, nil, nil])
    , rule
        (predicate "zip2" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (house [v "Color", v "Nation"]) (v "RemainingRows")])
        [call "zip2" [v "RemainingColors", v "RemainingNationalities", v "RemainingRows"]]
    , fact (predicate "zip3" [nil, nil, nil, nil])
    , rule
        (predicate "zip3" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (v "Drink") (v "RemainingDrinks"), cons (house [v "Color", v "Nation", v "Drink"]) (v "RemainingRows")])
        [call "zip3" [v "RemainingColors", v "RemainingNationalities", v "RemainingDrinks", v "RemainingRows"]]
    , fact (predicate "zip4" [nil, nil, nil, nil, nil])
    , rule
        (predicate "zip4" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (v "Drink") (v "RemainingDrinks"), cons (v "Smoke") (v "RemainingSmokingHabits"), cons (house [v "Color", v "Nation", v "Drink", v "Smoke"]) (v "RemainingRows")])
        [call "zip4" [v "RemainingColors", v "RemainingNationalities", v "RemainingDrinks", v "RemainingSmokingHabits", v "RemainingRows"]]
    , fact (predicate "zip5" [nil, nil, nil, nil, nil, nil])
    , rule
        (predicate "zip5" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (v "Drink") (v "RemainingDrinks"), cons (v "Smoke") (v "RemainingSmokingHabits"), cons (v "Pet") (v "RemainingPets"), cons (house [v "Color", v "Nation", v "Drink", v "Smoke", v "Pet"]) (v "RemainingRows")])
        [call "zip5" [v "RemainingColors", v "RemainingNationalities", v "RemainingDrinks", v "RemainingSmokingHabits", v "RemainingPets", v "RemainingRows"]]
    ]

house :: [Term Symbol] -> Term Symbol
house = struct "house"

a :: Symbol -> Term Symbol
a = atom

v :: String -> Term Symbol
v = var

nil :: Term Symbol
nil = atom "nil"

cons :: Term Symbol -> Term Symbol -> Term Symbol
cons headValue tailValue = struct "cons" [headValue, tailValue]

logicList :: Term Symbol -> [Term Symbol]
logicList (Atom "nil") = []
logicList (Struct "cons" [headValue, tailValue]) = headValue : logicList tailValue
logicList other = [other]

colorValues, nationalityValues, drinkValues, smokingValues, petValues :: Term Symbol
colorValues = symbols ["red", "green", "white", "yellow", "blue"]
nationalityValues = symbols ["brit", "swede", "dane", "norwegian", "german"]
drinkValues = symbols ["tea", "coffee", "milk", "beer", "water"]
smokingValues = symbols ["pall-mall", "dunhill", "blends", "blue-master", "prince"]
petValues = symbols ["birds", "cats", "horses", "dogs", "zebra"]

symbols :: [Symbol] -> Term Symbol
symbols = foldr (cons . a) nil
