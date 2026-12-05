module Combat
  ( isAlive
  , applyAction
  , battleOutcome
  , playRound
  ) where

import EnemyAI (chooseEnemyAction)
import Types (Action(..), BattleState(..), Character(..), Class(..), Outcome(..))

isAlive :: Character -> Bool
isAlive character = hp character > 0

battleOutcome :: BattleState -> Maybe Outcome
battleOutcome battle
  | not (isAlive (player battle)) = Just Defeat
  | not (isAlive (enemy battle)) = Just Victory
  | otherwise = Nothing

applyAction :: Action -> Character -> Character -> Either String (Character, Character, String)
applyAction Attack actor target =
  let normalDamage = max 1 (attackPower actor - defensePower target)
      (updatedTarget, damage) = damageTarget normalDamage target
  in Right (actor, updatedTarget, name actor ++ " attacks " ++ name target
       ++ " for " ++ show damage ++ " damage.")
applyAction Defend actor target =
  Right (actor { defending = True }, target, name actor ++ " defends.")
applyAction CastSpell actor target
  | classType actor /= Mage = Left "Only a Mage can cast a spell."
  | mana actor < 4 = Left "Not enough mana to cast a spell."
  | otherwise =
      let updatedActor = actor { mana = mana actor - 4 }
          (updatedTarget, damage) = damageTarget 10 target
      in Right (updatedActor, updatedTarget, name actor ++ " casts a spell on "
           ++ name target ++ " for " ++ show damage ++ " damage.")
applyAction DrinkPotion actor target
  | potions actor <= 0 = Left "No potions remaining."
  | hp actor >= maxHp actor = Left "HP is already at maximum."
  | otherwise =
      let healedHp = min (maxHp actor) (hp actor + 10)
          restoredHp = healedHp - hp actor
          updatedActor = actor { hp = healedHp, potions = potions actor - 1 }
      in Right (updatedActor, target, name actor ++ " drinks a potion and restores "
           ++ show restoredHp ++ " HP.")

playRound :: Action -> BattleState -> Either String BattleState
playRound action battle =
  case battleOutcome battle of
    Just _ -> Left "Combat has already ended."
    Nothing -> do
      (playerAfterAction, enemyAfterAction, playerMessage) <-
        applyAction action (player battle) (enemy battle)
      let afterPlayer = battle
            { player = playerAfterAction
            , enemy = enemyAfterAction
            , combatLog = combatLog battle ++ [playerMessage]
            }
      case battleOutcome afterPlayer of
        Just _ -> Right afterPlayer
        Nothing -> do
          (finalEnemy, finalPlayer, enemyMessage) <-
            applyAction (chooseEnemyAction enemyAfterAction)
              enemyAfterAction playerAfterAction
          Right (afterPlayer
            { player = finalPlayer
            , enemy = finalEnemy
            , combatLog = combatLog afterPlayer ++ [enemyMessage]
            })

-- Share active-defense handling and HP clamping between attack and spell.
damageTarget :: Int -> Character -> (Character, Int)
damageTarget normalDamage target =
  let damage = if defending target then max 1 (normalDamage `div` 2) else normalDamage
      updatedTarget = target { hp = max 0 (hp target - damage), defending = False }
  in (updatedTarget, damage)
