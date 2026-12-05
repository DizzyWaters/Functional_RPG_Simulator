module Game (parseClass, parseAction) where

import Data.Char (toLower)
import Types (Action(..), Class(..))

parseClass :: String -> Maybe Class
parseClass input =
  case normalizeInput input of
    "warrior" -> Just Warrior
    "mage" -> Just Mage
    "rogue" -> Just Rogue
    _ -> Nothing

parseAction :: String -> Maybe Action
parseAction input =
  case normalizeInput input of
    "attack" -> Just Attack
    "defend" -> Just Defend
    "cast spell" -> Just CastSpell
    "drink potion" -> Just DrinkPotion
    _ -> Nothing

normalizeInput :: String -> String
normalizeInput = map toLower . unwords . words
