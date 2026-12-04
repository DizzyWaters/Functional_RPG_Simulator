module Types
  ( Class(..)
  , Action(..)
  , Outcome(..)
  , Character(..)
  , BattleState(..)
  ) where

data Class = Warrior | Mage | Rogue
  deriving (Eq, Show)

data Action = Attack | Defend | CastSpell | DrinkPotion
  deriving (Eq, Show)

data Outcome = Victory | Defeat
  deriving (Eq, Show)

data Character = Character
  { name         :: String
  , classType    :: Class
  , hp           :: Int
  , maxHp        :: Int
  , attackPower  :: Int
  , defensePower :: Int
  , mana         :: Int
  , potions      :: Int
  , defending    :: Bool
  }
  deriving (Eq, Show)

data BattleState = BattleState
  { player    :: Character
  , enemy     :: Character
  , combatLog :: [String]
  }
  deriving (Eq, Show)
