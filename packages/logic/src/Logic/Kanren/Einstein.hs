{- HLINT ignore "Use lambda-case" -}

{- | Einstein's riddle expressed with relational goals.

Each category is a finite list whose order is the order of the five houses.
The relational @permute@ goal chooses an ordering, and @zipColumns@ relates
the category lists into rows. Puzzle statements are then ordinary relations
over those rows. This follows the same staged structure as the Prolog
formulation while using miniKanren-style goal composition rather than a
database of Horn clauses.
-}
module Logic.Kanren.Einstein (
    EinsteinSymbol (..),
    solveEinstein,
    solveWaterDrinkerAndZebraOwner,
)
where

import Logic.Kanren (Goal, Term (..), conj, delay, disj, eq, fresh, runKanren)

-- | Atoms and structure tags used by this one example.
data EinsteinSymbol
    = Red
    | Green
    | White
    | Yellow
    | Blue
    | Brit
    | Swede
    | Dane
    | Norwegian
    | German
    | Tea
    | Coffee
    | Milk
    | Beer
    | Water
    | PallMall
    | Dunhill
    | Blends
    | BlueMaster
    | Prince
    | Birds
    | Cats
    | Horses
    | Dogs
    | Zebra
    | House
    | Answer
    | Nil
    | Cons
    deriving stock (Eq, Show)

-- | Find one complete arrangement, in left-to-right house order.
solveEinstein :: [Logic.Kanren.Term EinsteinSymbol]
solveEinstein = Logic.Kanren.runKanren 1 einstein

-- | Ask the puzzle's second classic query, returning drinker and zebra owner.
solveWaterDrinkerAndZebraOwner :: [Logic.Kanren.Term EinsteinSymbol]
solveWaterDrinkerAndZebraOwner = Logic.Kanren.runKanren 1 waterAndZebra

einstein :: Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
einstein houses =
    freshMany 9 \variables ->
        case variables of
            [colors, nations, rows2, drinks, rows3, smokes, rows4, pets, allRows] ->
                Logic.Kanren.conj
                    [ permuteo (values [Red, Green, White, Yellow, Blue]) colors
                    , permuteo (values [Brit, Swede, Dane, Norwegian, German]) nations
                    , zipColumns [colors, nations] rows2
                    , memberHouse [Just (atom Red), Just (atom Brit)] rows2
                    , firstHouse [Nothing, Just (atom Norwegian)] rows2
                    , nextToHouse [Nothing, Just (atom Norwegian)] [Just (atom Blue), Nothing] rows2
                    , leftOfHouse [Just (atom Green), Nothing] [Just (atom White), Nothing] rows2
                    , permuteo (values [Tea, Coffee, Milk, Beer, Water]) drinks
                    , zipColumns [colors, nations, drinks] rows3
                    , memberHouse [Just (atom Green), Nothing, Just (atom Coffee)] rows3
                    , memberHouse [Nothing, Just (atom Dane), Just (atom Tea)] rows3
                    , thirdHouse [Nothing, Nothing, Just (atom Milk)] rows3
                    , permuteo (values [PallMall, Dunhill, Blends, BlueMaster, Prince]) smokes
                    , zipColumns [colors, nations, drinks, smokes] rows4
                    , memberHouse [Just (atom Yellow), Nothing, Nothing, Just (atom Dunhill)] rows4
                    , memberHouse [Nothing, Nothing, Just (atom Beer), Just (atom BlueMaster)] rows4
                    , memberHouse [Nothing, Just (atom German), Nothing, Just (atom Prince)] rows4
                    , permuteo (values [Birds, Cats, Horses, Dogs, Zebra]) pets
                    , zipColumns [colors, nations, drinks, smokes, pets] allRows
                    , Logic.Kanren.eq houses allRows
                    , memberHouse [Nothing, Nothing, Nothing, Just (atom PallMall), Just (atom Birds)] allRows
                    , memberHouse [Nothing, Just (atom Swede), Nothing, Nothing, Just (atom Dogs)] allRows
                    , nextToHouse [Nothing, Nothing, Nothing, Just (atom Blends), Nothing] [Nothing, Nothing, Nothing, Nothing, Just (atom Cats)] allRows
                    , nextToHouse [Nothing, Nothing, Nothing, Nothing, Just (atom Horses)] [Nothing, Nothing, Nothing, Just (atom Dunhill), Nothing] allRows
                    , nextToHouse [Nothing, Nothing, Just (atom Water), Nothing, Nothing] [Nothing, Nothing, Nothing, Just (atom Blends), Nothing] allRows
                    ]
            _ -> Logic.Kanren.eq houses (atom Nil)

waterAndZebra :: Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
waterAndZebra answer =
    Logic.Kanren.fresh \houses ->
        Logic.Kanren.fresh \waterDrinker ->
            Logic.Kanren.fresh \zebraOwner ->
                Logic.Kanren.conj
                    [ einstein houses
                    , memberHouse [Nothing, Just waterDrinker, Just (atom Water), Nothing, Nothing] houses
                    , memberHouse [Nothing, Just zebraOwner, Nothing, Nothing, Just (atom Zebra)] houses
                    , Logic.Kanren.eq answer (Logic.Kanren.KStruct Answer [waterDrinker, zebraOwner])
                    ]

-- | Select one value from a list and return the list with it removed.
selecto :: Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
selecto selected input output =
    Logic.Kanren.disj
        [ Logic.Kanren.fresh \tailValues -> Logic.Kanren.eq input (cons selected tailValues) `andThen` Logic.Kanren.eq output tailValues
        , Logic.Kanren.fresh \headValue ->
            Logic.Kanren.fresh \tailValues ->
                Logic.Kanren.fresh \remaining ->
                    Logic.Kanren.conj
                        [ Logic.Kanren.eq input (cons headValue tailValues)
                        , Logic.Kanren.eq output (cons headValue remaining)
                        , Logic.Kanren.delay (\() -> selecto selected tailValues remaining)
                        ]
        ]

-- | Relate a source list to any ordering containing exactly those values.
permuteo :: Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
permuteo input output =
    Logic.Kanren.disj
        [ Logic.Kanren.conj [Logic.Kanren.eq input nil, Logic.Kanren.eq output nil]
        , Logic.Kanren.fresh \headValue ->
            Logic.Kanren.fresh \tailValues ->
                Logic.Kanren.fresh \permutedTail ->
                    Logic.Kanren.fresh \outputHead ->
                        Logic.Kanren.fresh \outputTail ->
                            Logic.Kanren.conj
                                [ Logic.Kanren.eq input (cons headValue tailValues)
                                , Logic.Kanren.eq output (cons outputHead outputTail)
                                , selecto outputHead (cons headValue tailValues) permutedTail
                                , Logic.Kanren.delay (\() -> permuteo permutedTail outputTail)
                                ]
        ]

{- | Relate each item to a list containing it. The recursive branch advances
one cell, so this relation can also be used with a partially known list.
-}
membero :: Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
membero item listValue =
    Logic.Kanren.disj
        [ Logic.Kanren.fresh \tailValues -> Logic.Kanren.eq listValue (cons item tailValues)
        , Logic.Kanren.fresh \headValue ->
            Logic.Kanren.fresh \tailValues ->
                Logic.Kanren.conj
                    [ Logic.Kanren.eq listValue (cons headValue tailValues)
                    , Logic.Kanren.delay (\() -> membero item tailValues)
                    ]
        ]

memberHouse :: [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
memberHouse patternFields rows =
    freshMany (length patternFields) \variables ->
        let fields = zipWith choose patternFields variables
         in membero (house fields) rows
  where
    choose (Just value) _ = value
    choose Nothing variable = variable

firsto :: Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
firsto item listValue = Logic.Kanren.fresh \tailValues -> Logic.Kanren.eq listValue (cons item tailValues)

firstHouse :: [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
firstHouse fields rows =
    Logic.Kanren.fresh \row ->
        Logic.Kanren.conj [firsto row rows, matchesHouse fields row]

thirdHouse :: [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
thirdHouse fields rows =
    Logic.Kanren.fresh \firstValue ->
        Logic.Kanren.fresh \secondValue ->
            Logic.Kanren.fresh \row ->
                Logic.Kanren.fresh \tailValues ->
                    Logic.Kanren.conj
                        [ Logic.Kanren.eq rows (cons firstValue (cons secondValue (cons row tailValues)))
                        , matchesHouse fields row
                        ]

leftOfHouse :: [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
leftOfHouse leftFields rightFields rows =
    Logic.Kanren.fresh \leftRow ->
        Logic.Kanren.fresh \rightRow ->
            Logic.Kanren.fresh \afterRight ->
                Logic.Kanren.disj
                    [ Logic.Kanren.conj
                        [ Logic.Kanren.eq rows (cons leftRow (cons rightRow afterRight))
                        , matchesHouse leftFields leftRow
                        , matchesHouse rightFields rightRow
                        ]
                    , Logic.Kanren.fresh \headRow ->
                        Logic.Kanren.fresh \tailRows ->
                            Logic.Kanren.conj
                                [ Logic.Kanren.eq rows (cons headRow tailRows)
                                , Logic.Kanren.delay (\() -> leftOfHouse leftFields rightFields tailRows)
                                ]
                    ]

nextToHouse :: [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
nextToHouse leftFields rightFields rows =
    Logic.Kanren.disj
        [ leftOfHouse leftFields rightFields rows
        , leftOfHouse rightFields leftFields rows
        ]

matchesHouse :: [Maybe (Logic.Kanren.Term EinsteinSymbol)] -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
matchesHouse fields row =
    freshMany (length fields) \variables ->
        Logic.Kanren.conj
            [ Logic.Kanren.eq row (house (zipWith choose fields variables))
            , Logic.Kanren.conj [Logic.Kanren.eq variable expected | (Just expected, variable) <- zip fields variables]
            ]
  where
    choose (Just _) variable = variable
    choose Nothing variable = variable

-- | Align N lists position by position, producing one row per position.
zipColumns :: [Logic.Kanren.Term EinsteinSymbol] -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Goal EinsteinSymbol
zipColumns columns rows =
    Logic.Kanren.disj
        [ Logic.Kanren.conj (map (`Logic.Kanren.eq` nil) columns <> [Logic.Kanren.eq rows nil])
        , freshMany (2 * length columns + 1) \variables ->
            let (heads, remaining) = splitAt (length columns) variables
             in case splitAt (length columns) remaining of
                    (tails, rowTail : _) ->
                        let row = house heads
                         in Logic.Kanren.conj
                                ( zipWith3 (\column headValue tailValue -> Logic.Kanren.eq column (cons headValue tailValue)) columns heads tails
                                    <> [ Logic.Kanren.eq rows (cons row rowTail)
                                       , Logic.Kanren.delay (\() -> zipColumns tails rowTail)
                                       ]
                                )
                    (_, []) -> Logic.Kanren.disj []
        ]

freshMany :: Int -> ([Logic.Kanren.Term EinsteinSymbol] -> Logic.Kanren.Goal EinsteinSymbol) -> Logic.Kanren.Goal EinsteinSymbol
freshMany count relation = allocate count []
  where
    allocate remaining variables
        | remaining <= 0 = relation (reverse variables)
        | otherwise = Logic.Kanren.fresh \variable -> allocate (remaining - 1) (variable : variables)

andThen :: Logic.Kanren.Goal symbol -> Logic.Kanren.Goal symbol -> Logic.Kanren.Goal symbol
andThen left right = Logic.Kanren.conj [left, right]

values :: [EinsteinSymbol] -> Logic.Kanren.Term EinsteinSymbol
values = foldr (cons . atom) nil

house :: [Logic.Kanren.Term EinsteinSymbol] -> Logic.Kanren.Term EinsteinSymbol
house = Logic.Kanren.KStruct House

atom :: EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol
atom = Logic.Kanren.KAtom

nil :: Logic.Kanren.Term EinsteinSymbol
nil = Logic.Kanren.KAtom Nil

cons :: Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol -> Logic.Kanren.Term EinsteinSymbol
cons headValue tailValue = Logic.Kanren.KStruct Cons [headValue, tailValue]
