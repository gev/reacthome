module Logic.Variable (Variable (..)) where

-- Variable identities are scoped by the clause or query that contains them.
-- The solver replaces clause-local names with fresh identities at each call.
data Variable
    = NamedVariable String
    | FreshVariable Int
    deriving stock (Eq, Ord, Show)
