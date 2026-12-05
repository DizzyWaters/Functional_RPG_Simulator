module EnemyAI (chooseEnemyAction) where

import Types (Action(Attack, DrinkPotion), Character, hp, maxHp, potions)

chooseEnemyAction :: Character -> Action
chooseEnemyAction character
  | hp character <= maxHp character `div` 3
      && potions character > 0
      && hp character < maxHp character = DrinkPotion
  | otherwise = Attack
