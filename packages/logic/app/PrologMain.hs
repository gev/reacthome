{- HLINT ignore "Use camelCase" -}

module PrologMain (main) where

import Data.List (intercalate)
import Logic.Clause (Clause, fact, rule)
import Logic.Goal (Goal, call)
import Logic.Predicate (Predicate, predicate)
import Logic.Program (Program, program)
import Logic.Solver (solve)
import Logic.Substitution (reify)
import Logic.Term (Term (Atom, Struct), atom, struct, var)
import Prelude hiding (zip3)

type Symbol = String

-- Ready-to-use logic terms for the puzzle: variables are built with v,
-- while domain values are built with a. The rule can use them directly.
solutionName :: String
solutionName = "solution"

houses, colors, nations, r2, drinks :: Term Symbol
r3, smokes, r4, pets, answer :: Term Symbol
inputHead, inputTail, outputHead, outputTail, remainingInput :: Term Symbol
selected, headName, tailName, element, firstName :: Term Symbol
secondName, thirdName, rest, leftName, rightName :: Term Symbol
colorName, nationName, remainingColors, remainingNationalities, remainingRows :: Term Symbol
drinkName, remainingDrinks, smokeName, remainingSmokingHabits, petName :: Term Symbol
remainingPets, waterDrinker, zebraOwner :: Term Symbol
houses = v "Houses"
colors = v "Colors"
nations = v "Nations"
r2 = v "R2"
drinks = v "Drinks"
r3 = v "R3"
smokes = v "Smokes"
r4 = v "R4"
pets = v "Pets"
answer = v "Answer"
inputHead = v "InputHead"
inputTail = v "InputTail"
outputHead = v "OutputHead"
outputTail = v "OutputTail"
remainingInput = v "RemainingInput"
selected = v "Selected"
headName = v "Head"
tailName = v "Tail"
element = v "Element"
firstName = v "First"
secondName = v "Second"
thirdName = v "Third"
rest = v "Rest"
leftName = v "Left"
rightName = v "Right"
colorName = v "Color"
nationName = v "Nation"
remainingColors = v "RemainingColors"
remainingNationalities = v "RemainingNationalities"
remainingRows = v "RemainingRows"
drinkName = v "Drink"
remainingDrinks = v "RemainingDrinks"
smokeName = v "Smoke"
remainingSmokingHabits = v "RemainingSmokingHabits"
petName = v "Pet"
remainingPets = v "RemainingPets"
waterDrinker = v "WaterDrinker"
zebraOwner = v "ZebraOwner"

red, green, white, yellow, blue :: Term Symbol
brit, swede, dane, norwegian, german :: Term Symbol
tea, coffee, milk, beer, water :: Term Symbol
pall_mall, dunhill, blends, blue_master, prince :: Term Symbol
birds, cats, horses, dogs, zebra :: Term Symbol
red = a "red"
green = a "green"
white = a "white"
yellow = a "yellow"
blue = a "blue"
brit = a "brit"
swede = a "swede"
dane = a "dane"
norwegian = a "norwegian"
german = a "german"
tea = a "tea"
coffee = a "coffee"
milk = a "milk"
beer = a "beer"
water = a "water"
pall_mall = a "pall_mall"
dunhill = a "dunhill"
blends = a "blends"
blue_master = a "blue_master"
prince = a "prince"
birds = a "birds"
cats = a "cats"
horses = a "horses"
dogs = a "dogs"
zebra = a "zebra"

permutePredicate = "permute_r"
selectPredicate = "select_r"
memberPredicate = "member_r"
firstPredicate = "first_r"
thirdPredicate = "third_r"
leftOfPredicate = "left_of"
nextToPredicate = "next_to"
zip2Predicate = "zip2"
zip3Predicate = "zip3"
zip4Predicate = "zip4"
zip5Predicate = "zip5"
houseTag = "house"
emptyListTag = "nil"
listNodeTag = "cons"
anonymous1Prefix = "_1_"
anonymous2Prefix = "_2_"
anonymous3Prefix = "_3_"
anonymous4Prefix = "_4_"
anonymous5Prefix = "_5_"

noSolutionMessage = "No solution found."
solutionHeading = "Einstein puzzle solution (left to right):"
houseLinePrefix = "  "
valueSeparator = ", "
unexpectedHousePrefix = "  Unexpected house value: "
firstQueryHeading = "Query 1: solution(Houses)"
secondQueryHeading = "Query 2: water drinker and zebra owner"
housesHeading = "Houses:"
waterDrinkerLabel = "WaterDrinker = "
zebraOwnerLabel = "ZebraOwner = "

permutePredicate, selectPredicate, memberPredicate, firstPredicate, thirdPredicate, leftOfPredicate, nextToPredicate, zip2Predicate, zip3Predicate, zip4Predicate, zip5Predicate, houseTag, emptyListTag, listNodeTag :: String
anonymous1Prefix, anonymous2Prefix, anonymous3Prefix, anonymous4Prefix, anonymous5Prefix :: String
noSolutionMessage, solutionHeading, houseLinePrefix, valueSeparator, unexpectedHousePrefix :: String
firstQueryHeading, secondQueryHeading, housesHeading, waterDrinkerLabel, zebraOwnerLabel :: String
-- Ask for a complete arrangement. The answer variable is deliberately kept in
-- the query so reify can show the house list produced by a successful proof.
main :: IO ()
main = do
  putStrLn firstQueryHeading
  case solve einsteinProgram [solutionGoal answer] of
    [] -> putStrLn noSolutionMessage
    substitution : _ -> do
      putStrLn solutionHeading
      putStrLn housesHeading
      mapM_ printHouse (logicList (reify answer substitution))

  putStrLn ""
  putStrLn secondQueryHeading
  case solve einsteinProgram secondQuery of
    [] -> putStrLn noSolutionMessage
    substitution : _ -> do
      putStrLn $ waterDrinkerLabel <> render (reify waterDrinker substitution)
      putStrLn $ zebraOwnerLabel <> render (reify zebraOwner substitution)

secondQuery :: [Goal Symbol]
secondQuery =
  [ solutionGoal houses
  , member_r (house [_1 1, waterDrinker, water, _2 2, _3 3]) houses
  , member_r (house [_4 4, zebraOwner, _5 5, _1 6, zebra]) houses
  ]

printHouse :: Term Symbol -> IO ()
printHouse (Struct constructor [color, nation, drink, smoke, pet])
  | constructor == houseTag =
      putStrLn $ houseLinePrefix <> intercalate valueSeparator (map render [color, nation, drink, smoke, pet])
printHouse other = putStrLn $ unexpectedHousePrefix <> show other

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
  rule
    (solution houses)
    [ permute_r [red, green, white, yellow, blue] colors
    , permute_r [brit, swede, dane, norwegian, german] nations
    , zip2 colors nations r2
    , member_r (house [red, brit]) r2
    , first_r (house [_1 1, norwegian]) r2
    , next_to (house [_2 2, norwegian]) (house [blue, _3 3]) r2
    , left_of (house [green, _1 4]) (house [white, _2 5]) r2
    , permute_r [tea, coffee, milk, beer, water] drinks
    , zip3 colors nations drinks r3
    , member_r (house [green, _3 6, coffee]) r3
    , member_r (house [_4 7, dane, tea]) r3
    , third_r (house [_5 8, _1 9, milk]) r3
    , permute_r [pall_mall, dunhill, blends, blue_master, prince] smokes
    , zip4 colors nations drinks smokes r4
    , member_r (house [yellow, _2 10, _3 11, dunhill]) r4
    , member_r (house [_4 12, _5 13, beer, blue_master]) r4
    , member_r (house [_1 14, german, _2 15, prince]) r4
    , permute_r [birds, cats, horses, dogs, zebra] pets
    , zip5 colors nations drinks smokes pets houses
    , member_r (house [_3 16, _4 17, _5 18, pall_mall, birds]) houses
    , member_r (house [_1 19, swede, _2 20, _3 21, dogs]) houses
    , next_to (house [_4 22, _5 23, _1 24, blends, _2 25]) (house [_3 26, _4 27, _5 28, _1 29, cats]) houses
    , next_to (house [_2 30, _3 31, _4 32, _5 33, horses]) (house [_1 34, _2 35, _3 36, dunhill, _4 37]) houses
    , next_to (house [_5 38, _1 39, water, _2 40, _3 41]) (house [_4 42, _5 43, _1 44, blends, _2 45]) houses
    ]

libraryClauses :: [Clause Symbol]
libraryClauses =
  -- Lists use the usual recursive encoding: nil is empty, and cons stores
  -- one head element plus the remaining tail.
  [ fact (predicate permutePredicate [nil, nil])
  , -- A permutation of a nonempty list chooses one output head from anywhere
    -- in the input, then recursively permutes what remains. select removes
    -- that chosen value before recursion, so it cannot be chosen twice;
    -- when recursion reaches nil, every input value has been used once.
    rule
      (predicate permutePredicate [cons inputHead inputTail, cons outputHead outputTail])
      [ call selectPredicate [outputHead, cons inputHead inputTail, remainingInput]
      , call permutePredicate [remainingInput, outputTail]
      ]
  , -- select removes the head directly when it is the requested element,
    -- returning the tail as the remaining candidate list.
    fact (predicate selectPredicate [selected, cons selected inputTail, inputTail])
  , -- Or it preserves the current head and searches recursively in the tail.
    rule
      (predicate selectPredicate [selected, cons headName inputTail, cons headName outputTail])
      [call selectPredicate [selected, inputTail, outputTail]]
  , -- member succeeds when the requested element is the head of the list.
    fact (predicate memberPredicate [element, cons element tailName])
  , -- Otherwise member searches the remaining tail.
    rule
      (predicate memberPredicate [element, cons headName tailName])
      [call memberPredicate [element, tailName]]
  , -- first constrains the head position; third skips two positions first.
    fact (predicate firstPredicate [firstName, cons firstName rest])
  , fact (predicate thirdPredicate [thirdName, cons firstName (cons secondName (cons thirdName rest))])
  , -- leftOf matches two consecutive rows in left-to-right order.
    fact (predicate leftOfPredicate [leftName, rightName, cons leftName (cons rightName rest)])
  , -- If they are not at the current head, advance one row and try again.
    rule
      (predicate leftOfPredicate [leftName, rightName, cons headName tailName])
      [call leftOfPredicate [leftName, rightName, tailName]]
  , -- nextTo has one base case for each possible order of adjacent rows.
    fact (predicate nextToPredicate [firstName, secondName, cons firstName (cons secondName rest)])
  , fact (predicate nextToPredicate [firstName, secondName, cons secondName (cons firstName rest)])
  , -- Otherwise move forward one row and keep searching for the pair.
    rule
      (predicate nextToPredicate [firstName, secondName, cons headName tailName])
      [call nextToPredicate [firstName, secondName, tailName]]
  , -- Each zip relation stops only when all input lists are empty together.
    fact (predicate zip2Predicate [nil, nil, nil])
  , -- zip2 creates color/nationality rows, pairing elements at equal positions.
    rule
      (predicate zip2Predicate [cons colorName remainingColors, cons nationName remainingNationalities, cons (house [colorName, nationName]) remainingRows])
      [call zip2Predicate [remainingColors, remainingNationalities, remainingRows]]
  , -- zip3 adds drinks to those same positions, preserving house order.
    fact (predicate zip3Predicate [nil, nil, nil, nil])
  , rule
      (predicate zip3Predicate [cons colorName remainingColors, cons nationName remainingNationalities, cons drinkName remainingDrinks, cons (house [colorName, nationName, drinkName]) remainingRows])
      [call zip3Predicate [remainingColors, remainingNationalities, remainingDrinks, remainingRows]]
  , -- zip4 adds smoking brands to the aligned rows.
    fact (predicate zip4Predicate [nil, nil, nil, nil, nil])
  , rule
      (predicate zip4Predicate [cons colorName remainingColors, cons nationName remainingNationalities, cons drinkName remainingDrinks, cons smokeName remainingSmokingHabits, cons (house [colorName, nationName, drinkName, smokeName]) remainingRows])
      [call zip4Predicate [remainingColors, remainingNationalities, remainingDrinks, remainingSmokingHabits, remainingRows]]
  , -- zip5 adds pets and produces the complete five-field house records.
    fact (predicate zip5Predicate [nil, nil, nil, nil, nil, nil])
  , rule
      (predicate zip5Predicate [cons colorName remainingColors, cons nationName remainingNationalities, cons drinkName remainingDrinks, cons smokeName remainingSmokingHabits, cons petName remainingPets, cons (house [colorName, nationName, drinkName, smokeName, petName]) remainingRows])
      [call zip5Predicate [remainingColors, remainingNationalities, remainingDrinks, remainingSmokingHabits, remainingPets, remainingRows]]
  ]

{- | Group a house's properties in the fixed order: color, nationality,
drink, smoking brand, pet. Partial house terms use the same order.
-}
house :: [Term Symbol] -> Term Symbol
house = struct houseTag

-- | Short name for a constant term in the example's symbol vocabulary.
a :: Symbol -> Term Symbol
a = atom

-- | Short name for a named logic variable. Repeated names share bindings.
v :: String -> Term Symbol
v = var

{- | Five short families of Prolog-like anonymous variables. The integer
identifies an occurrence within its family; do not reuse the same pair
(_n, occurrence) in one clause, or those positions will share a variable.
The source name '_' is a Haskell wildcard and cannot name a term value.
-}
_1, _2, _3, _4, _5 :: Int -> Term Symbol
_1 = anonymous anonymous1Prefix
_2 = anonymous anonymous2Prefix
_3 = anonymous anonymous3Prefix
_4 = anonymous anonymous4Prefix
_5 = anonymous anonymous5Prefix

anonymous :: String -> Int -> Term Symbol
anonymous prefix occurrence = var (prefix <> show occurrence)

solution :: Term Symbol -> Predicate Symbol
solution value = predicate solutionName [value]

solutionGoal :: Term Symbol -> Goal Symbol
solutionGoal value = call solutionName [value]

permute_r :: [Term Symbol] -> Term Symbol -> Goal Symbol
permute_r values output = call permutePredicate [symbols values, output]

member_r, first_r, third_r :: Term Symbol -> Term Symbol -> Goal Symbol
member_r value values = call memberPredicate [value, values]
first_r value values = call firstPredicate [value, values]
third_r value values = call thirdPredicate [value, values]

select_r, left_of :: Term Symbol -> Term Symbol -> Term Symbol -> Goal Symbol
select_r selected input output = call selectPredicate [selected, input, output]
left_of left right values = call leftOfPredicate [left, right, values]

next_to :: Term Symbol -> Term Symbol -> Term Symbol -> Goal Symbol
next_to left right values = call nextToPredicate [left, right, values]

zip2 :: Term Symbol -> Term Symbol -> Term Symbol -> Goal Symbol
zip2 colors nations rows = call zip2Predicate [colors, nations, rows]

zip3 :: Term Symbol -> Term Symbol -> Term Symbol -> Term Symbol -> Goal Symbol
zip3 colors nations drinks rows = call zip3Predicate [colors, nations, drinks, rows]

zip4 :: Term Symbol -> Term Symbol -> Term Symbol -> Term Symbol -> Term Symbol -> Goal Symbol
zip4 colors nations drinks smokes rows = call zip4Predicate [colors, nations, drinks, smokes, rows]

zip5 :: Term Symbol -> Term Symbol -> Term Symbol -> Term Symbol -> Term Symbol -> Term Symbol -> Goal Symbol
zip5 colors nations drinks smokes pets houses = call zip5Predicate [colors, nations, drinks, smokes, pets, houses]

-- | Empty-list constructor in the logic-level list representation.
nil :: Term Symbol
nil = atom emptyListTag

-- | Nonempty-list constructor: first element followed by the remaining list.
cons :: Term Symbol -> Term Symbol -> Term Symbol
cons headValue tailValue = struct listNodeTag [headValue, tailValue]

{- | Convert a solved logic list to a Haskell list for display only. Search
itself operates on the Term representation and does not call this decoder.
-}
logicList :: Term Symbol -> [Term Symbol]
logicList (Atom name) | name == emptyListTag = []
logicList (Struct name [headValue, tailValue]) | name == listNodeTag = headValue : logicList tailValue
logicList other = [other]

-- | Encode a host list as a recursive logical list using cons and nil.
symbols :: [Term Symbol] -> Term Symbol
symbols = foldr cons nil
