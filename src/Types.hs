module Types
  ( Class(..)
  , Action(..)
  , Outcome(..)
  , Character(..)
  , BattleState(..)
  , createCharacter
  , initialEnemy
  , initialBattle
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

createCharacter :: String -> Class -> Character
createCharacter characterName characterClass =
  case characterClass of
    Warrior -> Character
      { name = characterName
      , classType = Warrior
      , hp = 30
      , maxHp = 30
      , attackPower = 8
      , defensePower = 3
      , mana = 0
      , potions = 2
      , defending = False
      }
    Mage -> Character
      { name = characterName
      , classType = Mage
      , hp = 22
      , maxHp = 22
      , attackPower = 6
      , defensePower = 1
      , mana = 12
      , potions = 2
      , defending = False
      }
    Rogue -> Character
      { name = characterName
      , classType = Rogue
      , hp = 24
      , maxHp = 24
      , attackPower = 9
      , defensePower = 2
      , mana = 0
      , potions = 2
      , defending = False
      }

initialEnemy :: Character
initialEnemy = Character
  { name = "Goblin"
  , classType = Warrior
  , hp = 30
  , maxHp = 30
  , attackPower = 7
  , defensePower = 2
  , mana = 0
  , potions = 1
  , defending = False
  }

initialBattle :: String -> Class -> BattleState
initialBattle characterName characterClass = BattleState
  { player = createCharacter characterName characterClass
  , enemy = initialEnemy
  , combatLog = []
  }
