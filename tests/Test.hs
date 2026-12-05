module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import Combat (applyAction, battleOutcome, isAlive)
import EnemyAI (chooseEnemyAction)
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

evaluationChecks :: IO [Bool]
evaluationChecks = do
  let oneHp = samplePlayer { hp = 1 }
      fullHp = samplePlayer { hp = maxHp samplePlayer }
      zeroHp = samplePlayer { hp = 0 }
      negativeHp = samplePlayer { hp = -1 }
      initial = initialBattle "Ada" Mage
      nearDeath = sampleBattle
        { player = oneHp, enemy = sampleEnemy { hp = 1 } }
      victory = nearDeath { enemy = sampleEnemy { hp = 0 } }
      defeat = nearDeath { player = zeroHp }
      alteredBattles =
        [ battle
            { player = (player battle) { defending = True }
            , enemy = (enemy battle) { defending = True }
            , combatLog = ["Different log"]
            }
        | battle <- [nearDeath, victory, defeat]
        ]
      bothDead =
        [ sampleBattle
            { player = samplePlayer { hp = playerHp }
            , enemy = sampleEnemy { hp = enemyHp }
            }
        | playerHp <- [0, -1], enemyHp <- [0, -1]
        ]
  sequence
    [ check "one HP is alive" (isAlive oneHp) (show oneHp)
    , check "maximum HP is alive" (isAlive fullHp) (show fullHp)
    , check "zero HP is not alive" (not (isAlive zeroHp)) (show zeroHp)
    , check "negative HP is not alive"
        (not (isAlive negativeHp)) (show negativeHp)
    , check "initial battle is ongoing"
        (battleOutcome initial == Nothing) (show initial)
    , check "one HP on both sides is ongoing"
        (battleOutcome nearDeath == Nothing) (show nearDeath)
    , check "living player and zero HP enemy is victory"
        (battleOutcome victory == Just Victory) (show victory)
    , check "zero HP player and living enemy is defeat"
        (battleOutcome defeat == Just Defeat) (show defeat)
    , check "log and defense flags do not affect outcomes"
        (map battleOutcome alteredBattles ==
          [Nothing, Just Victory, Just Defeat]) (show alteredBattles)
    , check "both dead gives defeat for zero and negative HP"
        (all (== Just Defeat) (map battleOutcome bothDead)) (show bothDead)
    ]

actionChecks :: IO [Bool]
actionChecks = sequence
  [ check label (actual == expected) (show (expected, actual))
  | (label, actual, expected) <- cases
  ]
  where
    actor = Character "Ada" Mage 10 30 8 3 12 2 True
    target = Character "Goblin" Warrior 30 30 7 2 0 1 False
    attack :: Character -> Character -> Int -> Int -> Either String (Character, Character, String)
    attack a t h d = Right (a, t { hp = h, defending = False },
      "Ada attacks Goblin for " ++ show d ++ " damage.")
    spell :: Character -> Character -> Int -> Int -> Either String (Character, Character, String)
    spell a t h d = Right (a { mana = mana a - 4 }, t { hp = h, defending = False },
      "Ada casts a spell on Goblin for " ++ show d ++ " damage.")
    potion :: Character -> Int -> Int -> Either String (Character, Character, String)
    potion a h restored = Right (a { hp = h, potions = potions a - 1 }, target,
      "Ada drinks a potion and restores " ++ show restored ++ " HP.")
    secondHit = do
      (_, firstTarget, _) <- applyAction Attack actor (target { defending = True })
      applyAction Attack actor firstTarget
    healedDefense = do
      (healed, _, _) <- applyAction DrinkPotion actor target
      applyAction Attack target healed
    cases =
      [ ("defense consumed once", secondHit, attack actor target 21 6)
      , ("healing preserves defense until hit", healedDefense, Right (target, actor { hp = 18, potions = 1, defending = False }, "Goblin attacks Ada for 2 damage."))
      , ("potion preserves defending target", applyAction DrinkPotion actor (target { defending = True }), Right (actor { hp = 20, potions = 1 }, target { defending = True }, "Ada drinks a potion and restores 10 HP."))
      , ("defend preserves defending target", applyAction Defend actor (target { defending = True }), Right (actor, target { defending = True }, "Ada defends."))
      , ("normal attack", applyAction Attack (actor) (target), attack (actor) (target) 24 6)
      ,       ("equal attack defense", applyAction Attack (actor { attackPower = 2 }) (target), attack (actor { attackPower = 2 }) (target) 29 1)
      ,       ("below defense", applyAction Attack (actor { attackPower = 1 }) (target), attack (actor { attackPower = 1 }) (target) 29 1)
      ,       ("exact lethal", applyAction Attack (actor) (target { hp = 6 }), attack (actor) (target { hp = 6 }) 0 6)
      ,       ("overkill", applyAction Attack (actor) (target { hp = 2 }), attack (actor) (target { hp = 2 }) 0 6)
      ,       ("defended even", applyAction Attack (actor) (target { defending = True }), attack (actor) (target { defending = True }) 27 3)
      ,       ("defended odd", applyAction Attack (actor { attackPower = 9 }) (target { defending = True }), attack (actor { attackPower = 9 }) (target { defending = True }) 27 3)
      ,       ("defended minimum", applyAction Attack (actor { attackPower = 1 }) (target { defending = True }), attack (actor { attackPower = 1 }) (target { defending = True }) 29 1)
      ,       ("defended lethal", applyAction Attack (actor) (target { hp = 2, defending = True }), attack (actor) (target { hp = 2, defending = True }) 0 3)
      ,       ("spell mana 12", applyAction CastSpell (actor { mana = 12 }) target, spell (actor { mana = 12 }) target 20 10)
      ,       ("spell mana 4", applyAction CastSpell (actor { mana = 4 }) target, spell (actor { mana = 4 }) target 20 10)
      ,       ("spell mana 5", applyAction CastSpell (actor { mana = 5 }) target, spell (actor { mana = 5 }) target 20 10)
      ,       ("spell ignores defense", applyAction CastSpell actor (target { defensePower = 99 }), spell actor (target { defensePower = 99 }) 20 10)
      ,       ("defended spell 30", applyAction CastSpell actor (target { hp = 30, defending = True }), spell actor (target { hp = 30, defending = True }) 25 5)
      ,       ("defended spell 2", applyAction CastSpell actor (target { hp = 2, defending = True }), spell actor (target { hp = 2, defending = True }) 0 5)
      ,       ("insufficient mana 3", applyAction CastSpell (actor { mana = 3 }) target, Left "Not enough mana to cast a spell.")
      ,       ("insufficient mana 0", applyAction CastSpell (actor { mana = 0 }) target, Left "Not enough mana to cast a spell.")
      ,       ("Warrior spell rejection", applyAction CastSpell (actor { classType = Warrior }) target, Left "Only a Mage can cast a spell.")
      ,       ("Rogue spell rejection", applyAction CastSpell (actor { classType = Rogue }) target, Left "Only a Mage can cast a spell.")
      ,       ("potion at HP 10", applyAction DrinkPotion (actor { hp = 10 }) target, potion (actor { hp = 10 }) 20 10)
      ,       ("potion at HP 25", applyAction DrinkPotion (actor { hp = 25 }) target, potion (actor { hp = 25 }) 30 5)
      ,       ("potion at HP 20", applyAction DrinkPotion (actor { hp = 20 }) target, potion (actor { hp = 20 }) 30 10)
      ,       ("last potion", applyAction DrinkPotion (actor { potions = 1 }) target, potion (actor { potions = 1 }) 20 10)
      ,       ("full HP rejection", applyAction DrinkPotion (actor { hp = 30 }) target, Left "HP is already at maximum.")
      ,       ("no potion rejection", applyAction DrinkPotion (actor { potions = 0 }) target, Left "No potions remaining.")
      ,       ("defend False", applyAction Defend (actor { defending = False }) target, Right (actor, target, "Ada defends."))
      ,       ("defend True", applyAction Defend (actor { defending = True }) target, Right (actor, target, "Ada defends."))
      ]

enemyAIChecks :: IO [Bool]
enemyAIChecks = sequence
  [ check label (actual == expected) (show (expected, actual))
  | (label, enemies, expected) <- cases
  , let actual = map chooseEnemyAction enemies
  ]
  where
    atThreshold = initialEnemy { hp = 10 }
    aboveThreshold = initialEnemy { hp = 11 }
    belowThreshold = initialEnemy { hp = 9 }
    changeOtherAttributes character = character
      { name = "Different enemy"
      , classType = Mage
      , attackPower = 12
      , defensePower = 4
      , mana = 8
      , defending = True
      }
    cases =
      [ ("enemy above healing threshold", [aboveThreshold], [Attack])
      , ("enemy at healing threshold with one potion", [atThreshold], [DrinkPotion])
      , ("enemy below healing threshold with one potion", [belowThreshold], [DrinkPotion])
      , ("enemy below healing threshold with multiple potions",
          [belowThreshold { potions = 2 }], [DrinkPotion])
      , ("enemy below healing threshold with no potions",
          [belowThreshold { potions = 0 }], [Attack])
      , ("enemy at full HP", [initialEnemy], [Attack])
      , ("enemy threshold uses maximum HP and integer division",
          [initialEnemy { hp = 6, maxHp = 20 }, initialEnemy { hp = 7, maxHp = 20 }],
          [DrinkPotion, Attack])
      , ("enemy choice ignores unrelated attributes",
          [atThreshold, changeOtherAttributes atThreshold,
           aboveThreshold, changeOtherAttributes aboveThreshold],
          [DrinkPotion, DrinkPotion, Attack, Attack])
      ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      results <- typeChecks
      initializationResults <- initializationChecks
      evaluationResults <- evaluationChecks
      actions <- actionChecks
      enemyChoices <- enemyAIChecks
      if and (results ++ initializationResults ++ evaluationResults ++ actions ++ enemyChoices)
        then putStrLn "All 63 checks passed."
        else exitFailure
    ["--self-test-failure"] -> do
      passed <- check "intentional runner failure" False
        "Expected failure used to verify reporting and nonzero exit status."
      if passed then pure () else exitFailure
    _ -> do
      putStrLn "Usage: tests [--self-test-failure]"
      exitFailure
