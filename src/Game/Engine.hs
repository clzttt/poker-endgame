-- | 状态流转：开局、出牌/Pass、胜负判定。纯函数。
module Game.Engine
  ( initialState
  , outcome
  , checkPlay
  , applyMove
  , describeMove
  ) where

import Control.Monad (unless, when)
import qualified Data.Set as Set

import Game.Rules
import Game.Types

-- | 开局：手牌多的一方先出；张数相同则玩家先出。
initialState :: Hand -> Hand -> GameState
initialState human computer =
  GameState
    { gsHuman = human
    , gsComputer = computer
    , gsToMove = first
    , gsTable = Nothing
    }
  where
    first
      | Set.size computer > Set.size human = Computer
      | otherwise = Human

-- | 先出完手牌的一方获胜。
outcome :: GameState -> Outcome
outcome gs
  | Set.null (gsHuman gs) = Winner Human
  | Set.null (gsComputer gs) = Winner Computer
  | otherwise = Ongoing

-- | 当前玩家想打出这组牌：返回要采用的牌型，或不能出的原因。
--
-- 同花顺有两种解读（顺子 / 同花）：跟牌时取第一个能压住桌面的解读；
-- 自由出牌时取第一种（顺子）。
checkPlay :: [Card] -> GameState -> Either String Combo
checkPlay cards gs = do
  when (null cards) (Left "Select some cards first.")
  unless (all (`Set.member` handOf (gsToMove gs) gs) cards) (Left notInHand)
  case classifyAll cards of
    [] -> Left illegal
    interps@(first : _) -> case gsTable gs of
      Nothing -> Right first
      Just (_, old) -> case filter ((`canBeat` comboShape old) . comboShape) interps of
        (c : _) -> Right c
        [] -> Left (cannotBeat (comboShape first) (comboShape old))
  where
    illegal = "Illegal combo. Allowed: single, pair, triple (no kickers), straight 5+ (no 2), flush of 5."

-- | 执行一步。
--
-- * 出牌：牌必须在手里，且（若桌面有牌）该牌型能压住桌面。
--   'Combo' 只能由 "Game.Rules" 构造，所以牌型本身一定合法。
-- * Pass：只能在跟牌时 Pass；Pass 后桌面清空，对方获得自由出牌权。
applyMove :: Move -> GameState -> Either String GameState
applyMove mv gs
  | outcome gs /= Ongoing = Left "The game is over."
  | otherwise = case mv of
      Pass -> case gsTable gs of
        Nothing -> Left "You have the lead: you must play, not pass."
        Just _ -> Right gs {gsToMove = other p, gsTable = Nothing}
      Play combo -> do
        let cards = comboCards combo
            hand = handOf p gs
        unless (all (`Set.member` hand) cards) (Left notInHand)
        case gsTable gs of
          Just (_, old)
            | not (comboShape combo `canBeat` comboShape old) ->
                Left (cannotBeat (comboShape combo) (comboShape old))
          _ -> Right ()
        let hand' = hand `Set.difference` Set.fromList cards
        Right ((setHand p hand' gs) {gsToMove = other p, gsTable = Just (p, combo)})
  where
    p = gsToMove gs

notInHand :: String
notInHand = "Those cards are not in the hand."

cannotBeat :: ComboShape -> ComboShape -> String
cannotBeat new old =
  "A " ++ describeShape new ++ " does not beat the " ++ describeShape old ++ "."

describeMove :: Move -> String
describeMove Pass = "PASS"
describeMove (Play c) =
  describeShape (comboShape c) ++ " (" ++ unwords (map cardLabel (comboCards c)) ++ ")"
