module Game (parseClass, parseAction, runGame) where

import Combat (battleOutcome, playRound)
import Data.Char (isSpace, toLower)
import System.IO (hFlush, stdout)
import System.IO.Error (catchIOError, isEOFError)
import Types
  ( Action(..)
  , BattleState(..)
  , Character(..)
  , Class(..)
  , Outcome(..)
  , initialBattle
  )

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

runGame :: IO ()
runGame = do
  selectedName <- promptName
  case selectedName of
    Nothing -> pure ()
    Just playerName -> do
      selectedClass <- promptClass
      case selectedClass of
        Nothing -> pure ()
        Just playerClass -> battleLoop (initialBattle playerName playerClass)

promptLine :: String -> IO (Maybe String)
promptLine prompt = do
  putStrLn prompt
  hFlush stdout
  catchIOError (Just <$> getLine) $ \err ->
    if isEOFError err
      then do
        putStrLn "End of input. Exiting."
        pure Nothing
      else ioError err

promptName :: IO (Maybe String)
promptName = do
  input <- promptLine "Enter your character name."
  case input of
    Just playerName
      | all isSpace playerName -> do
          putStrLn "Enter a name with at least one non-whitespace character."
          promptName
    _ -> pure input

promptClass :: IO (Maybe Class)
promptClass = do
  input <- promptLine "Choose a class (warrior, mage, rogue)."
  case input of
    Nothing -> pure Nothing
    Just choice ->
      case parseClass choice of
        Nothing -> do
          putStrLn "Invalid class. Choose warrior, mage or rogue."
          promptClass
        Just playerClass -> pure (Just playerClass)

battleLoop :: BattleState -> IO ()
battleLoop battle = do
  displayBattle battle
  case battleOutcome battle of
    Just Victory -> putStrLn "Victory!"
    Just Defeat -> putStrLn "Defeat."
    Nothing -> promptAction battle

promptAction :: BattleState -> IO ()
promptAction battle = do
  input <- promptLine "Choose an action (attack, defend, cast spell, drink potion)."
  case input of
    Nothing -> pure ()
    Just choice ->
      case parseAction choice of
        Nothing -> do
          putStrLn "Invalid action. Enter one of the listed commands."
          promptAction battle
        Just action ->
          case playRound action battle of
            Left message -> do
              putStrLn message
              promptAction battle
            Right next -> do
              mapM_ putStrLn (drop (length (combatLog battle)) (combatLog next))
              battleLoop next

displayBattle :: BattleState -> IO ()
displayBattle battle = do
  let hero = player battle
      opponent = enemy battle
  putStrLn ("Player " ++ name hero ++ " (" ++ show (classType hero) ++ ")"
    ++ combatStatus hero ++ " | Mana " ++ show (mana hero))
  putStrLn ("Enemy " ++ name opponent ++ combatStatus opponent)

combatStatus :: Character -> String
combatStatus character =
  " | HP " ++ show (hp character) ++ "/" ++ show (maxHp character)
    ++ " | Potions " ++ show (potions character)
    ++ " | Defending " ++ (if defending character then "yes" else "no")
