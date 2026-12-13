{- | The finite house positions shared by the Glue examples and both Kanren
backends. They are the values of the variables in this particular puzzle.
-}
module Logic.Relational.Position (HousePosition (..), parsePosition, positionName) where

import Data.Char (toLower)
import Data.Text (Text)
import Data.Text qualified as T
import Kanren.Core (Logical)

data HousePosition = First | Second | Third | Fourth | Fifth
    deriving stock (Eq, Ord, Show, Enum, Bounded)

instance Logical HousePosition

parsePosition :: Text -> Maybe HousePosition
parsePosition value =
    lookup (T.toLower value) (zip names [First .. Fifth])
  where
    names = ["first", "second", "third", "fourth", "fifth"]

positionName :: HousePosition -> Text
positionName = T.pack . map toLower . show
