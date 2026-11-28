-- | 界面状态与交互逻辑（gloss 的 play 模型：事件 → 新状态，时间步进 → 新状态）。
module GUI.App
  ( World (..)
  , initialWorld
  , handleEvent
  , stepWorld
  , humanCards
  , humansTurn
  , buttonEnabled
  , hintCards
  ) where

import Data.Set (Set)
import qualified Data.Set as Set
import Graphics.Gloss.Interface.Pure.Game
  ( Event (..)
  , Key (..)
  , KeyState (..)
  , MouseButton (..)
  , SpecialKey (..)
  )

import Game.AI (TT, bestMove, moverWins, pliesToEnd)
import Game.Engine (applyMove, checkPlay, describeMove, outcome)
import Game.Puzzle (puzzleState)
import Game.Rules (describeShape)
import Game.Types
import GUI.Layout

data World = World
  { wGame :: !GameState
  , wSelected :: !(Set Card)
  , wTT :: !TT
  -- ^ 置换表跨回合、跨重开复用（规则不变，缓存一直有效）
  , wAiTimer :: !Float
  , wHint :: !(Maybe (Move, Int))
  , wMessage :: !String
  }

-- | 电脑出牌前的停顿（秒），让玩家看清局面。
aiDelay :: Float
aiDelay = 0.8

initialWorld :: TT -> World
initialWorld tt =
  World
    { wGame = puzzleState
    , wSelected = Set.empty
    , wTT = tt
    , wAiTimer = 0
    , wHint = Nothing
    , wMessage = "Your lead. Click cards to select them, then PLAY. HINT asks the solver."
    }

humanCards :: World -> [Card]
humanCards = Set.toAscList . gsHuman . wGame

humansTurn :: World -> Bool
humansTurn w = outcome g == Ongoing && gsToMove g == Human
  where
    g = wGame w

buttonEnabled :: World -> Button -> Bool
buttonEnabled _ BtnRestart = True
buttonEnabled w BtnPass = humansTurn w && gsTable (wGame w) /= Nothing
buttonEnabled w _ = humansTurn w

hintCards :: World -> Set Card
hintCards w = case wHint w of
  Just (Play c, _) -> Set.fromList (comboCards c)
  _ -> Set.empty

------------------------------------------------------------------------------
-- 事件

handleEvent :: Event -> World -> World
handleEvent ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> leftClick pos w
  EventKey (MouseButton RightButton) Down _ _ -> w {wSelected = Set.empty}
  EventKey (Char 'r') Down _ _ -> restart w
  EventKey (Char 'p') Down _ _ -> pressButton BtnPass w
  EventKey (Char 'h') Down _ _ -> pressButton BtnHint w
  EventKey (SpecialKey KeyEnter) Down _ _ -> pressButton BtnPlay w
  EventKey (SpecialKey KeySpace) Down _ _ -> pressButton BtnPlay w
  _ -> w

leftClick :: (Float, Float) -> World -> World
leftClick pos w
  | Just b <- hitButton pos = pressButton b w
  | humansTurn w
  , Just i <- hitCard raised pos =
      case drop i cards of
        (c : _) -> w {wSelected = toggle c (wSelected w)}
        [] -> w
  | otherwise = w
  where
    cards = humanCards w
    raised = map (`Set.member` wSelected w) cards
    toggle c s
      | Set.member c s = Set.delete c s
      | otherwise = Set.insert c s

pressButton :: Button -> World -> World
pressButton BtnRestart w = restart w
pressButton b w
  | outcome g /= Ongoing = w {wMessage = "Game over. Press RESTART (or R) to play again."}
  | gsToMove g /= Human = w
  | otherwise = case b of
      BtnPlay ->
        case chosenCombo of
          Left err -> w {wMessage = err}
          Right combo -> case applyMove (Play combo) g of
            Left err -> w {wMessage = err}
            Right g' -> afterHumanMove ("You played " ++ describeShape (comboShape combo) ++ ".") g' w
      BtnPass -> case applyMove Pass g of
        Left err -> w {wMessage = err}
        Right g' -> afterHumanMove "You passed. The AI leads." g' w
      BtnHint -> case bestMove (wTT w) g of
        Nothing -> w
        Just (mv, score, tt') ->
          w
            { wTT = tt'
            , wHint = Just (mv, score)
            , wSelected = case mv of
                Play c -> Set.fromList (comboCards c)
                Pass -> Set.empty
            , wMessage = hintText mv score
            }
      BtnRestart -> restart w
  where
    g = wGame w
    -- 选中的正是提示的那手牌时，按提示的牌型出（同花顺可能有两种解读）
    chosenCombo = case wHint w of
      Just (Play c, _)
        | Set.fromList (comboCards c) == wSelected w -> Right c
      _ -> checkPlay (Set.toList (wSelected w)) g

hintText :: Move -> Int -> String
hintText mv score = "HINT: " ++ describeMove mv ++ "  ->  " ++ verdict
  where
    n = pliesToEnd score
    verdict
      | moverWins score = "forced win in " ++ show n ++ " plies"
      | otherwise = "lost against perfect play (" ++ show n ++ " plies)"

afterHumanMove :: String -> GameState -> World -> World
afterHumanMove msg g' w =
  w
    { wGame = g'
    , wSelected = Set.empty
    , wHint = Nothing
    , wAiTimer = 0
    , wMessage = msg ++ suffix
    }
  where
    suffix = case outcome g' of
      Winner Human -> " You win!"
      _ -> ""

restart :: World -> World
restart w = (initialWorld (wTT w)) {wMessage = "Puzzle restarted. Your lead."}

------------------------------------------------------------------------------
-- 时间步进：轮到电脑时，停顿一下再走最优步

stepWorld :: Float -> World -> World
stepWorld dt w
  | outcome g /= Ongoing || gsToMove g /= Computer = w
  | wAiTimer w + dt < aiDelay = w {wAiTimer = wAiTimer w + dt}
  | otherwise = case bestMove (wTT w) g of
      Nothing -> w
      Just (mv, _, tt') -> case applyMove mv g of
        Left err -> w {wTT = tt', wAiTimer = 0, wMessage = "AI error: " ++ err}
        Right g' ->
          w
            { wGame = g'
            , wTT = tt'
            , wAiTimer = 0
            , wHint = Nothing
            , wMessage = aiText mv g'
            }
  where
    g = wGame w

aiText :: Move -> GameState -> String
aiText Pass _ = "AI passed. Your lead - play anything."
aiText (Play c) g'
  | outcome g' == Winner Computer = "AI played " ++ shape ++ " and emptied its hand. AI wins!"
  | otherwise = "AI played " ++ shape ++ ". Beat it or PASS."
  where
    shape = describeShape (comboShape c)
