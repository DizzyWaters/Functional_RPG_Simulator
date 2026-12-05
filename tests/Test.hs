module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import Combat (applyAction, battleOutcome, isAlive, playRound)
import EnemyAI (chooseEnemyAction)
import Game (parseAction, parseClass)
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

roundChecks :: IO [Bool]
roundChecks = do
  let startingBattle = initialBattle "Ada" Warrior
      ada = player startingBattle
      goblin = enemy startingBattle
      playerAttackMessage = "Ada attacks Goblin for 6 damage."
      enemyAttackMessage = "Goblin attacks Ada for 4 damage."
      enemyHealMessage = "Goblin drinks a potion and restores 10 HP."
      normalRound = startingBattle
        { player = ada { hp = 26 }
        , enemy = goblin { hp = 24 }
        , combatLog = [playerAttackMessage, enemyAttackMessage]
        }
      previousMessages = ["Earlier player action", "Earlier enemy action"]
      loggedBattle = startingBattle { combatLog = previousMessages }
      expectedLoggedRound = normalRound
        { combatLog = previousMessages ++ combatLog normalRound }
      rejectedSpell = playRound CastSpell loggedBattle
      rejectedPotion = playRound DrinkPotion loggedBattle
      retryRound = playRound Attack loggedBattle
      winningRound = startingBattle
        { enemy = goblin { hp = 0 }, combatLog = [playerAttackMessage] }
      losingRound = normalRound { player = ada { hp = 0 } }
      completedBattles =
        [ winningRound
        , losingRound
        , startingBattle { player = ada { hp = 0 }, enemy = goblin { hp = 0 } }
        , startingBattle { enemy = goblin { hp = -1 } }
        ]
      enemyNearThreshold = startingBattle { enemy = goblin { hp = 16 } }
      enemyHealingRound = startingBattle
        { enemy = goblin { hp = 20, potions = 0 }
        , combatLog = [playerAttackMessage, enemyHealMessage]
        }
      enemyOutOfPotions = startingBattle { enemy = goblin { hp = 16, potions = 0 } }
      enemyAttackRound = normalRound { enemy = goblin { hp = 10, potions = 0 } }
      defenseConsumed = startingBattle
        { player = ada { hp = 28, defending = False }
        , combatLog = ["Ada defends.", "Goblin attacks Ada for 2 damage."]
        }
      defensePersisted = enemyHealingRound
        { player = ada { defending = True }
        , combatLog = ["Ada defends.", enemyHealMessage]
        }
      playerHealingRound = startingBattle
        { player = ada { hp = 18, potions = 1 }
        , combatLog = ["Ada drinks a potion and restores 10 HP.", enemyAttackMessage]
        }
  sequence
    [ checkRound "normal round applies player then enemy"
        (playRound Attack startingBattle) normalRound Nothing
    , check "round preserves existing log entries and original state"
        (retryRound == Right expectedLoggedRound
          && loggedBattle == BattleState ada goblin previousMessages)
        (show (loggedBattle, expectedLoggedRound, retryRound))
    , check "rejected player actions return no successor and allow a retry"
        (rejectedSpell == Left "Only a Mage can cast a spell."
          && rejectedPotion == Left "HP is already at maximum."
          && retryRound == Right expectedLoggedRound)
        (show (rejectedSpell, rejectedPotion, retryRound))
    , checkRound "player victory skips the enemy turn"
        (playRound Attack (startingBattle { enemy = goblin { hp = 6 } }))
        winningRound (Just Victory)
    , checkRound "enemy attack can end the round in defeat"
        (playRound Attack (startingBattle { player = ada { hp = 3 } }))
        losingRound (Just Defeat)
    , let results = map (playRound CastSpell) completedBattles
      in check "completed battles reject actions before validation"
           (all (== Left "Combat has already ended.") results) (show results)
    , checkRound "enemy heals after player damage reaches the threshold"
        (playRound Attack enemyNearThreshold) enemyHealingRound Nothing
    , checkRound "enemy attacks at low HP when out of potions"
        (playRound Attack enemyOutOfPotions) enemyAttackRound Nothing
    , checkRound "enemy damage consumes player defense"
        (playRound Defend startingBattle) defenseConsumed Nothing
    , checkRound "player defense persists when the enemy heals"
        (playRound Defend (startingBattle { enemy = goblin { hp = 10 } }))
        defensePersisted Nothing
    , checkRound "player potion takes effect before the enemy attack"
        (playRound DrinkPotion (startingBattle { player = ada { hp = 12 } }))
        playerHealingRound Nothing
    ]
  where
    checkRound label actual expected outcome =
      check label (actual == Right expected && fmap battleOutcome actual == Right outcome)
        (show ((expected, outcome), (actual, fmap battleOutcome actual)))

roundHistory :: BattleState -> [Action] -> [Either String BattleState]
roundHistory initial actions = drop 1 (scanl nextRound (Right initial) actions)
  where
    nextRound previous action =
      case previous of
        Left reason -> Left reason
        Right battle -> playRound action battle

integrationChecks :: IO [Bool]
integrationChecks = do
  let warriorBattle = initialBattle "Ada" Warrior
      mageBattle = initialBattle "Ada" Mage
      warrior = player warriorBattle
      mage = player mageBattle
      goblin = enemy warriorBattle
      warriorAttack = "Ada attacks Goblin for 6 damage."
      mageAttack = "Ada attacks Goblin for 4 damage."
      spellCast = "Ada casts a spell on Goblin for 10 damage."
      goblinHitsWarrior = "Goblin attacks Ada for 4 damage."
      goblinHitsMage = "Goblin attacks Ada for 6 damage."
      goblinHeals = "Goblin drinks a potion and restores 10 HP."
      warriorHeals = "Ada drinks a potion and restores 4 HP."
      warriorExchange = [warriorAttack, goblinHitsWarrior]
      mageExchange = [mageAttack, goblinHitsMage]
      warriorPotionExchange = [warriorHeals, goblinHitsWarrior]

      manaRounds = roundHistory mageBattle [CastSpell, CastSpell, CastSpell]
      expectedManaRounds = expectedRounds mageBattle
        [ (mage { hp = 16, mana = 8 }, goblin { hp = 20 }, [spellCast, goblinHitsMage])
        , (mage { hp = 16, mana = 4 }, goblin { hp = 20, potions = 0 }, [spellCast, goblinHeals])
        , (mage { hp = 10, mana = 0 }, goblin { hp = 10, potions = 0 }, [spellCast, goblinHitsMage])
        ]
      afterSpells = finalRound manaRounds
      rejectedSpell = afterSpells >>= playRound CastSpell
      retryRound = afterSpells >>= playRound Attack
      expectedRetry = mageBattle
        { player = mage { hp = 4, mana = 0 }
        , enemy = goblin { hp = 6, potions = 0 }
        , combatLog = [spellCast, goblinHitsMage, spellCast, goblinHeals,
                       spellCast, goblinHitsMage, mageAttack, goblinHitsMage]
        }

      potionRounds = roundHistory warriorBattle [Attack, DrinkPotion, DrinkPotion]
      expectedPotionRounds = expectedRounds warriorBattle
        [ (warrior { hp = 26 }, goblin { hp = 24 }, warriorExchange)
        , (warrior { hp = 26, potions = 1 }, goblin { hp = 24 }, warriorPotionExchange)
        , (warrior { hp = 26, potions = 0 }, goblin { hp = 24 }, warriorPotionExchange)
        ]
      rejectedPotion = finalRound potionRounds >>= playRound DrinkPotion

      -- Seed the healing turn so player defense can survive the first response.
      defenseStart = warriorBattle { enemy = goblin { hp = 10 } }
      defenseRounds = roundHistory defenseStart [Defend, Attack, Attack]
      expectedDefenseRounds = expectedRounds defenseStart
        [ (warrior { defending = True }, goblin { hp = 20, potions = 0 },
            ["Ada defends.", goblinHeals])
        , (warrior { hp = 28 }, goblin { hp = 14, potions = 0 },
            [warriorAttack, "Goblin attacks Ada for 2 damage."])
        , (warrior { hp = 24 }, goblin { hp = 8, potions = 0 }, warriorExchange)
        ]

      victoryActions = replicate 7 Attack
      victoryRounds = roundHistory warriorBattle victoryActions
      expectedVictoryRounds = expectedRounds warriorBattle
        [ (warrior { hp = 26 }, goblin { hp = 24 }, warriorExchange)
        , (warrior { hp = 22 }, goblin { hp = 18 }, warriorExchange)
        , (warrior { hp = 18 }, goblin { hp = 12 }, warriorExchange)
        , (warrior { hp = 18 }, goblin { hp = 16, potions = 0 }, [warriorAttack, goblinHeals])
        , (warrior { hp = 14 }, goblin { hp = 10, potions = 0 }, warriorExchange)
        , (warrior { hp = 10 }, goblin { hp = 4, potions = 0 }, warriorExchange)
        , (warrior { hp = 10 }, goblin { hp = 0, potions = 0 }, [warriorAttack])
        ]
      defeatRounds = roundHistory mageBattle (replicate 4 Attack)
      expectedDefeatRounds = expectedRounds mageBattle
        [ (mage { hp = 16 }, goblin { hp = 26 }, mageExchange)
        , (mage { hp = 10 }, goblin { hp = 22 }, mageExchange)
        , (mage { hp = 4 }, goblin { hp = 18 }, mageExchange)
        , (mage { hp = 0 }, goblin { hp = 14 }, mageExchange)
        ]
      victory = finalRound victoryRounds
      defeat = finalRound defeatRounds
      repeatedVictory = roundHistory (initialBattle "Ada" Warrior) victoryActions
      terminalAttempts = map (>>= playRound Attack) [victory, defeat]
  sequence
    [ checkResults "Mage exhausts mana across rounds"
        (manaRounds, map (fmap battleOutcome) manaRounds, rejectedSpell)
        (map Right expectedManaRounds, replicate 3 (Right Nothing),
          Left "Not enough mana to cast a spell.")
    , checkResults "player exhausts potions across rounds"
        (potionRounds, map (fmap battleOutcome) potionRounds, rejectedPotion)
        (map Right expectedPotionRounds, replicate 3 (Right Nothing),
          Left "No potions remaining.")
    , checkResults "enemy spends its potion and then attacks at low HP"
        (take 2 (drop 3 victoryRounds))
        (map Right (take 2 (drop 3 expectedVictoryRounds)))
    , checkResults "defense carries across rounds and is consumed once"
        (defenseRounds, map (fmap battleOutcome) defenseRounds)
        (map Right expectedDefenseRounds, replicate 3 (Right Nothing))
    , checkResults "complete encounter ends in victory"
        (victoryRounds, map (fmap battleOutcome) victoryRounds)
        (map Right expectedVictoryRounds, replicate 6 (Right Nothing) ++ [Right (Just Victory)])
    , checkResults "complete encounter ends in defeat"
        (defeatRounds, map (fmap battleOutcome) defeatRounds)
        (map Right expectedDefeatRounds, replicate 3 (Right Nothing) ++ [Right (Just Defeat)])
    , checkResults "a valid retry uses the last successful state"
        (rejectedSpell, retryRound, fmap battleOutcome retryRound)
        (Left "Not enough mana to cast a spell.", Right expectedRetry, Right Nothing)
    , checkResults "combat logs stay chronological across rounds"
        (map (fmap combatLog) victoryRounds, map (fmap combatLog) defeatRounds)
        (map (Right . combatLog) expectedVictoryRounds,
          map (Right . combatLog) expectedDefeatRounds)
    , checkResults "terminal states reject further actions"
        (terminalAttempts, fmap (length . combatLog) victory, fmap (length . combatLog) defeat)
        (replicate 2 (Left "Combat has already ended."), Right 13, Right 8)
    , checkResults "identical encounters produce identical states"
        (repeatedVictory, fmap battleOutcome victory,
          fmap battleOutcome (finalRound repeatedVictory))
        (victoryRounds, Right (Just Victory), Right (Just Victory))
    ]
  where
    expectedRounds initial rounds = drop 1 (scanl appendExpectedRound initial rounds)
      where
        appendExpectedRound battle (expectedPlayer, expectedEnemy, messages) =
          BattleState expectedPlayer expectedEnemy (combatLog battle ++ messages)

    finalRound rounds =
      case reverse rounds of
        result : _ -> result
        [] -> Left "Test scenario produced no round results."

    checkResults label actual expected =
      check label (actual == expected) (show (expected, actual))

parsingChecks :: IO [Bool]
parsingChecks = sequence
  [ checkResult "canonical class names"
      (map parseClass ["warrior", "mage", "rogue"])
      [Just Warrior, Just Mage, Just Rogue]
  , checkResult "class input is case insensitive"
      (parseClass "mAgE") (Just Mage)
  , checkResult "class input ignores surrounding whitespace"
      (parseClass " \trogue ") (Just Rogue)
  , let inputs = ["", " \t ", "paladin", "1", "mage extra"]
    in checkResult "invalid class input is rejected"
         (map parseClass inputs) (replicate (length inputs) Nothing)
  , checkResult "canonical action names"
      (map parseAction ["attack", "defend", "cast spell", "drink potion"])
      [Just Attack, Just Defend, Just CastSpell, Just DrinkPotion]
  , checkResult "action input is case insensitive"
      (parseAction "CaSt SpElL") (Just CastSpell)
  , checkResult "action input normalizes surrounding and repeated whitespace"
      (parseAction " \tdrink  \t potion ") (Just DrinkPotion)
  , let inputs = ["", " \t ", "heal", "1", "castspell", "attack now"]
    in checkResult "invalid action input is rejected"
         (map parseAction inputs) (replicate (length inputs) Nothing)
  ]
  where
    checkResult label actual expected =
      check label (actual == expected) (show (expected, actual))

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
      rounds <- roundChecks
      integrations <- integrationChecks
      parsing <- parsingChecks
      if and (results ++ initializationResults ++ evaluationResults
          ++ actions ++ enemyChoices ++ rounds ++ integrations ++ parsing)
        then putStrLn "All 92 checks passed."
        else exitFailure
    ["--self-test-failure"] -> do
      passed <- check "intentional runner failure" False
        "Expected failure used to verify reporting and nonzero exit status."
      if passed then pure () else exitFailure
    _ -> do
      putStrLn "Usage: tests [--self-test-failure]"
      exitFailure
