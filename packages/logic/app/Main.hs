module Main (main) where

import Data.List (intercalate)
import Logic.Clause (Clause, fact, rule)
import Logic.Goal (call)
import Logic.Predicate (predicate)
import Logic.Program (Program, program)
import Logic.Solver (solve)
import Logic.Substitution (reify)
import Logic.Term (Term (Atom, Struct), atom, struct, var)

type Symbol = String

-- Ask for a complete arrangement. The answer variable is deliberately kept in
-- the query so reify can show the house list produced by a successful proof.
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

{- | Assemble the reusable list relations and the single puzzle rule into one
knowledge base. The helper relations define list operations; the puzzle rule
supplies the finite facts and constraints specific to this example.
-}
einsteinProgram :: Program Symbol
einsteinProgram = program (libraryClauses <> [einsteinRule])

einsteinRule :: Clause Symbol
einsteinRule =
  -- This rule describes the whole puzzle as a conjunction: every goal in
  -- the body must succeed. Shared variable names carry assignments between
  -- goals; a failed constraint makes the resolver backtrack to another
  -- candidate ordering.
  rule
    (predicate "solution" [v "Houses"])
    [ -- Choose which color belongs to each of the five ordered houses.
      -- Since colorValues contains each color once, permute enforces that
      -- every house gets one color and no color is reused or omitted.
      call "permute" [colorValues, v "Colors"]
    , -- Choose one nationality per house, again using every listed value
      -- exactly once. This encodes the puzzle's one-person-per-house setup.
      call "permute" [nationalityValues, v "Nationalities"]
    , -- Zip the two ordered assignments into partial house records. Position
      -- 1 in both lists is the first house, position 2 the second, etc.
      call "zip2" [v "Colors", v "Nationalities", v "ColorAndNationRows"]
    , -- The Brit lives in the red house. member searches the rows; matching
      -- this partial record binds its color and nationality fields while
      -- leaving no constraint on other fields (not added yet).
      call "member" [house [a "red", a "brit"], v "ColorAndNationRows"]
    , -- The Norwegian lives in the first house. first only matches the list
      -- head, so the first row's nationality must unify with norwegian.
      call "first" [house [v "FirstHouseColor", a "norwegian"], v "ColorAndNationRows"]
    , -- The Norwegian lives next to the blue house. nextTo checks adjacent
      -- rows in either order; the unmentioned field is unconstrained.
      call "nextTo" [house [v "NorwegianHouseColor", a "norwegian"], house [a "blue", v "BlueHouseNation"], v "ColorAndNationRows"]
    , -- The green house is immediately to the left of the white house.
      -- leftOf matches consecutive rows in this order, not merely any rows
      -- whose positions happen to be ordered.
      call "leftOf" [house [a "green", v "GreenHouseNation"], house [a "white", v "WhiteHouseNation"], v "ColorAndNationRows"]
    , -- Choose a one-to-one assignment of the five drinks to the five
      -- houses. The puzzle says each drink occurs once, so permutation is
      -- the finite-domain enumeration and the all-different constraint.
      call "permute" [drinkValues, v "Drinks"]
    , -- Add each house's drink to the same position in its existing row.
      -- Colors and nationalities are reused, preserving earlier bindings.
      call "zip3" [v "Colors", v "Nationalities", v "Drinks", v "ColorNationAndDrinkRows"]
    , -- The owner of the green house drinks coffee. The row pattern fixes
      -- color and drink; its nationality is a fresh unconstrained field.
      call "member" [house [a "green", v "GreenHouseNationAfterZip", a "coffee"], v "ColorNationAndDrinkRows"]
    , -- The Dane drinks tea. One row must satisfy both property values.
      call "member" [house [v "DaneHouseColor", a "dane", a "tea"], v "ColorNationAndDrinkRows"]
    , -- The person in the middle house drinks milk. third selects exactly
      -- the third row of the ordered five-house list.
      call "third" [house [v "MiddleHouseColor", v "MiddleHouseNation", a "milk"], v "ColorNationAndDrinkRows"]
    , -- Enumerate a one-to-one assignment of the five smoking brands.
      call "permute" [smokingValues, v "SmokingHabits"]
    , -- Extend every row with its smoking brand without changing row order.
      call "zip4" [v "Colors", v "Nationalities", v "Drinks", v "SmokingHabits", v "RowsThroughSmoking"]
    , -- The owner of the yellow house smokes Dunhill; member finds the row
      -- where these two fields meet.
      call "member" [house [a "yellow", v "YellowHouseNation", v "YellowHouseDrink", a "dunhill"], v "RowsThroughSmoking"]
    , -- The person who smokes Blue Master drinks beer.
      call "member" [house [v "BlueMasterHouseColor", v "BlueMasterHouseNation", a "beer", a "blue-master"], v "RowsThroughSmoking"]
    , -- The German smokes Prince.
      call "member" [house [v "GermanHouseColor", a "german", v "GermanHouseDrink", a "prince"], v "RowsThroughSmoking"]
    , -- Enumerate the one-to-one assignment of pets. As with other
      -- categories, this avoids separate pairwise inequality constraints.
      call "permute" [petValues, v "Pets"]
    , -- Combine all five ordered category lists into the final answer.
      call "zip5" [v "Colors", v "Nationalities", v "Drinks", v "SmokingHabits", v "Pets", v "Houses"]
    , -- The person who smokes Pall Mall keeps birds.
      call "member" [house [v "PallMallHouseColor", v "PallMallHouseNation", v "PallMallHouseDrink", a "pall-mall", a "birds"], v "Houses"]
    , -- The Swede keeps dogs.
      call "member" [house [v "SwedeHouseColor", a "swede", v "SwedeHouseDrink", v "SwedeSmokingHabit", a "dogs"], v "Houses"]
    , -- The person who smokes Blends lives next to the person who keeps cats.
      call "nextTo" [house [v "BlendsHouseColor", v "BlendsHouseNation", v "BlendsHouseDrink", a "blends", v "BlendsHousePet"], house [v "CatsHouseColor", v "CatsHouseNation", v "CatsHouseDrink", v "CatsHouseSmoking", a "cats"], v "Houses"]
    , -- The person who keeps horses lives next to the person who smokes Dunhill.
      call "nextTo" [house [v "HorsesHouseColor", v "HorsesHouseNation", v "HorsesHouseDrink", v "HorsesHouseSmoking", a "horses"], house [v "DunhillHouseColor", v "DunhillHouseNation", v "DunhillHouseDrink", a "dunhill", v "DunhillHousePet"], v "Houses"]
    , -- The person who drinks water lives next to the person who smokes Blends.
      call "nextTo" [house [v "WaterHouseColor", v "WaterHouseNation", a "water", v "WaterHouseSmoking", v "WaterHousePet"], house [v "BlendsHouseColor2", v "BlendsHouseNation2", v "BlendsHouseDrink2", a "blends", v "BlendsHousePet2"], v "Houses"]
    ]

libraryClauses :: [Clause Symbol]
libraryClauses =
  -- Lists use the usual recursive encoding: nil is empty, and cons stores
  -- one head element plus the remaining tail.
  [ fact (predicate "permute" [nil, nil])
  , -- A permutation of a nonempty list chooses one output head from anywhere
    -- in the input, then recursively permutes what remains. select removes
    -- that chosen value before recursion, so it cannot be chosen twice;
    -- when recursion reaches nil, every input value has been used once.
    rule
      (predicate "permute" [cons (v "InputHead") (v "InputTail"), cons (v "OutputHead") (v "OutputTail")])
      [ call "select" [v "OutputHead", cons (v "InputHead") (v "InputTail"), v "RemainingInput"]
      , call "permute" [v "RemainingInput", v "OutputTail"]
      ]
  , -- select removes the head directly when it is the requested element,
    -- returning the tail as the remaining candidate list.
    fact (predicate "select" [v "Selected", cons (v "Selected") (v "InputTail"), v "InputTail"])
  , -- Or it preserves the current head and searches recursively in the tail.
    rule
      (predicate "select" [v "Selected", cons (v "Head") (v "InputTail"), cons (v "Head") (v "OutputTail")])
      [call "select" [v "Selected", v "InputTail", v "OutputTail"]]
  , -- member succeeds when the requested element is the head of the list.
    fact (predicate "member" [v "Element", cons (v "Element") (v "Tail")])
  , -- Otherwise member searches the remaining tail.
    rule
      (predicate "member" [v "Element", cons (v "Head") (v "Tail")])
      [call "member" [v "Element", v "Tail"]]
  , -- first constrains the head position; third skips two positions first.
    fact (predicate "first" [v "First", cons (v "First") (v "Rest")])
  , fact (predicate "third" [v "Third", cons (v "First") (cons (v "Second") (cons (v "Third") (v "Rest")))])
  , -- leftOf matches two consecutive rows in left-to-right order.
    fact (predicate "leftOf" [v "Left", v "Right", cons (v "Left") (cons (v "Right") (v "Rest"))])
  , -- If they are not at the current head, advance one row and try again.
    rule
      (predicate "leftOf" [v "Left", v "Right", cons (v "Head") (v "Tail")])
      [call "leftOf" [v "Left", v "Right", v "Tail"]]
  , -- nextTo has one base case for each possible order of adjacent rows.
    fact (predicate "nextTo" [v "First", v "Second", cons (v "First") (cons (v "Second") (v "Rest"))])
  , fact (predicate "nextTo" [v "First", v "Second", cons (v "Second") (cons (v "First") (v "Rest"))])
  , -- Otherwise move forward one row and keep searching for the pair.
    rule
      (predicate "nextTo" [v "First", v "Second", cons (v "Head") (v "Tail")])
      [call "nextTo" [v "First", v "Second", v "Tail"]]
  , -- Each zip relation stops only when all input lists are empty together.
    fact (predicate "zip2" [nil, nil, nil])
  , -- zip2 creates color/nationality rows, pairing elements at equal positions.
    rule
      (predicate "zip2" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (house [v "Color", v "Nation"]) (v "RemainingRows")])
      [call "zip2" [v "RemainingColors", v "RemainingNationalities", v "RemainingRows"]]
  , -- zip3 adds drinks to those same positions, preserving house order.
    fact (predicate "zip3" [nil, nil, nil, nil])
  , rule
      (predicate "zip3" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (v "Drink") (v "RemainingDrinks"), cons (house [v "Color", v "Nation", v "Drink"]) (v "RemainingRows")])
      [call "zip3" [v "RemainingColors", v "RemainingNationalities", v "RemainingDrinks", v "RemainingRows"]]
  , -- zip4 adds smoking brands to the aligned rows.
    fact (predicate "zip4" [nil, nil, nil, nil, nil])
  , rule
      (predicate "zip4" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (v "Drink") (v "RemainingDrinks"), cons (v "Smoke") (v "RemainingSmokingHabits"), cons (house [v "Color", v "Nation", v "Drink", v "Smoke"]) (v "RemainingRows")])
      [call "zip4" [v "RemainingColors", v "RemainingNationalities", v "RemainingDrinks", v "RemainingSmokingHabits", v "RemainingRows"]]
  , -- zip5 adds pets and produces the complete five-field house records.
    fact (predicate "zip5" [nil, nil, nil, nil, nil, nil])
  , rule
      (predicate "zip5" [cons (v "Color") (v "RemainingColors"), cons (v "Nation") (v "RemainingNationalities"), cons (v "Drink") (v "RemainingDrinks"), cons (v "Smoke") (v "RemainingSmokingHabits"), cons (v "Pet") (v "RemainingPets"), cons (house [v "Color", v "Nation", v "Drink", v "Smoke", v "Pet"]) (v "RemainingRows")])
      [call "zip5" [v "RemainingColors", v "RemainingNationalities", v "RemainingDrinks", v "RemainingSmokingHabits", v "RemainingPets", v "RemainingRows"]]
  ]

{- | Group a house's properties in the fixed order: color, nationality,
drink, smoking brand, pet. Partial house terms use the same order.
-}
house :: [Term Symbol] -> Term Symbol
house = struct "house"

-- | Short name for a constant term in the example's symbol vocabulary.
a :: Symbol -> Term Symbol
a = atom

-- | Short name for a named logic variable. Repeated names share bindings.
v :: String -> Term Symbol
v = var

-- | Empty-list constructor in the logic-level list representation.
nil :: Term Symbol
nil = atom "nil"

-- | Nonempty-list constructor: first element followed by the remaining list.
cons :: Term Symbol -> Term Symbol -> Term Symbol
cons headValue tailValue = struct "cons" [headValue, tailValue]

{- | Convert a solved logic list to a Haskell list for display only. Search
itself operates on the Term representation and does not call this decoder.
-}
logicList :: Term Symbol -> [Term Symbol]
logicList (Atom "nil") = []
logicList (Struct "cons" [headValue, tailValue]) = headValue : logicList tailValue
logicList other = [other]

-- These are finite domains for the five house properties. Because each list
-- contains five distinct symbols and each is permuted, every category is a
-- one-to-one assignment across the five ordered house positions.
colorValues, nationalityValues, drinkValues, smokingValues, petValues :: Term Symbol
colorValues = symbols ["red", "green", "white", "yellow", "blue"]
nationalityValues = symbols ["brit", "swede", "dane", "norwegian", "german"]
drinkValues = symbols ["tea", "coffee", "milk", "beer", "water"]
smokingValues = symbols ["pall-mall", "dunhill", "blends", "blue-master", "prince"]
petValues = symbols ["birds", "cats", "horses", "dogs", "zebra"]

-- | Encode a host list as a recursive logical list using cons and nil.
symbols :: [Symbol] -> Term Symbol
symbols = foldr (cons . a) nil
