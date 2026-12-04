module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import Types

-- A named check returns its result after reporting any failure details.
check :: String -> Bool -> String -> IO Bool
check label passed details = do
  putStrLn ((if passed then "PASS: " else "FAIL: ") ++ label)
  if passed then pure () else putStrLn ("  " ++ details)
  pure passed

-- Explicit fixtures exercise records without implementing character creation.
samplePlayer :: Character
samplePlayer = Character
  { name = "Ada"
  , classType = Mage
  , hp = 17
  , maxHp = 22
  , attackPower = 6
  , defensePower = 1
  , mana = 8
  , potions = 2
  , defending = False
  }

sampleEnemy :: Character
sampleEnemy = Character "Test enemy" Warrior 25 30 7 2 0 1 False

sampleBattle :: BattleState
sampleBattle = BattleState
  { player = samplePlayer
  , enemy = sampleEnemy
  , combatLog = ["First message", "Second message"]
  }

typeChecks :: IO [Bool]
typeChecks = do
  let updatedPlayer = samplePlayer { hp = 12, defending = True }
      updatedBattle = sampleBattle { player = updatedPlayer }
      loggedBattle = sampleBattle
        { combatLog = combatLog sampleBattle ++ ["Third message"] }
  sequence
    [ check "character construction and selectors"
        (name samplePlayer == "Ada" && classType samplePlayer == Mage
          && hp samplePlayer == 17 && maxHp samplePlayer == 22
          && attackPower samplePlayer == 6 && defensePower samplePlayer == 1
          && mana samplePlayer == 8 && potions samplePlayer == 2
          && not (defending samplePlayer))
        (show samplePlayer)
    , check "record equality compares values"
        (samplePlayer == Character "Ada" Mage 17 22 6 1 8 2 False
          && samplePlayer /= updatedPlayer
          && sampleBattle == BattleState samplePlayer sampleEnemy
               ["First message", "Second message"]
          && sampleBattle /= updatedBattle)
        (show (samplePlayer, updatedPlayer, sampleBattle, updatedBattle))
    , check "character update preserves other fields and original"
        (updatedPlayer == Character "Ada" Mage 12 22 6 1 8 2 True
          && hp samplePlayer == 17 && not (defending samplePlayer))
        (show (samplePlayer, updatedPlayer))
    , check "battle construction and selectors"
        (player sampleBattle == samplePlayer
          && enemy sampleBattle == sampleEnemy
          && combatLog sampleBattle == ["First message", "Second message"])
        (show sampleBattle)
    , check "nested update preserves enemy, log and original player"
        (player updatedBattle == updatedPlayer
          && enemy updatedBattle == sampleEnemy
          && combatLog updatedBattle == combatLog sampleBattle
          && player sampleBattle == samplePlayer
          && hp (player sampleBattle) == 17)
        (show (sampleBattle, updatedBattle))
    , check "log append preserves chronological order and original state"
        (combatLog loggedBattle ==
            ["First message", "Second message", "Third message"]
          && player loggedBattle == samplePlayer
          && enemy loggedBattle == sampleEnemy
          && combatLog sampleBattle == ["First message", "Second message"])
        (show (sampleBattle, loggedBattle))
    ]

initializationChecks :: IO [Bool]
initializationChecks = do
  -- Expected values are independent of the production initialization functions.
  let expectedWarrior = Character
        { name = "Wren", classType = Warrior, hp = 30, maxHp = 30
        , attackPower = 8, defensePower = 3, mana = 0
        , potions = 2, defending = False
        }
      expectedMage = Character
        { name = "Mira", classType = Mage, hp = 22, maxHp = 22
        , attackPower = 6, defensePower = 1, mana = 12
        , potions = 2, defending = False
        }
      expectedRogue = Character
        { name = "Robin", classType = Rogue, hp = 24, maxHp = 24
        , attackPower = 9, defensePower = 2, mana = 0
        , potions = 2, defending = False
        }
      expectedEnemy = Character
        { name = "Goblin", classType = Warrior, hp = 30, maxHp = 30
        , attackPower = 7, defensePower = 2, mana = 0
        , potions = 1, defending = False
        }
      warrior = createCharacter "Wren" Warrior
      mage = createCharacter "Mira" Mage
      rogue = createCharacter "Robin" Rogue
      names = [name (createCharacter "Other name" Warrior),
               name (createCharacter "  Mira  " Mage),
               name (createCharacter "" Rogue)]
      warriorBattle = initialBattle "Wren" Warrior
      mageBattle = initialBattle "Mira" Mage
      rogueBattle = initialBattle "Robin" Rogue
  sequence
    [ check "Warrior starting attributes"
        (warrior == expectedWarrior) (show (expectedWarrior, warrior))
    , check "Mage starting attributes"
        (mage == expectedMage) (show (expectedMage, mage))
    , check "Rogue starting attributes"
        (rogue == expectedRogue) (show (expectedRogue, rogue))
    , check "supplied names are preserved unchanged"
        (names == ["Other name", "  Mira  ", ""]) (show names)
    , check "initial enemy attributes"
        (initialEnemy == expectedEnemy) (show (expectedEnemy, initialEnemy))
    , check "Warrior initial battle and empty log"
        (warriorBattle == BattleState
          { player = expectedWarrior, enemy = expectedEnemy, combatLog = [] })
        (show warriorBattle)
    , check "Mage initial battle and empty log"
        (mageBattle == BattleState
          { player = expectedMage, enemy = expectedEnemy, combatLog = [] })
        (show mageBattle)
    , check "Rogue initial battle and empty log"
        (rogueBattle == BattleState
          { player = expectedRogue, enemy = expectedEnemy, combatLog = [] })
        (show rogueBattle)
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      results <- typeChecks
      initializationResults <- initializationChecks
      if and (results ++ initializationResults)
        then putStrLn "All 14 shared-type and initialization checks passed."
        else exitFailure
    ["--self-test-failure"] -> do
      passed <- check "intentional runner failure" False
        "Expected failure used to verify reporting and nonzero exit status."
      if passed then pure () else exitFailure
    _ -> do
      putStrLn "Usage: tests [--self-test-failure]"
      exitFailure
