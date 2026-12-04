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

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      results <- typeChecks
      if and results
        then putStrLn "All 6 shared-type checks passed."
        else exitFailure
    ["--self-test-failure"] -> do
      passed <- check "intentional runner failure" False
        "Expected failure used to verify reporting and nonzero exit status."
      if passed then pure () else exitFailure
    _ -> do
      putStrLn "Usage: tests [--self-test-failure]"
      exitFailure
