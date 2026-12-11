{- | First-order terms used by the logic language.

An atom is a constant. A structure is a function symbol applied to an
ordered list of argument terms. A variable is a placeholder that may be
bound by unification. Terms are finite syntax trees, not evaluated host
values.
-}
module Logic.Term
    ( Variable
    , Term (..)
    , var
    , atom
    , struct
    )
where

import Logic.Variable (Variable (..))

data Term symbol
    = Var Variable
    | Atom symbol
    | Struct symbol [Term symbol]
    deriving stock (Eq, Show)

-- | Represent a named logical variable. The name is only an identity label.
var :: String -> Term symbol
var = Var . NamedVariable

-- | Represent a constant term.
atom :: symbol -> Term symbol
atom = Atom

-- | Represent a function symbol applied to its arguments.
struct :: symbol -> [Term symbol] -> Term symbol
struct = Struct
