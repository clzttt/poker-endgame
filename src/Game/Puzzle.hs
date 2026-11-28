-- | 内置的唯一残局：玩家 18 张 vs 电脑 4 张，玩家先出。
module Game.Puzzle
  ( puzzleHuman
  , puzzleComputer
  , puzzleState
  ) where

import qualified Data.Set as Set

import Game.Engine (initialState)
import Game.Types

-- | ♠3 ♥4 ♦4 ♥5 ♣5 ♠6 ♦6 ♦7 ♥7 ♣9 ♠9 ♦Q ♠Q ♣Q ♣K ♦K ♠K ♠2
puzzleHuman :: Hand
puzzleHuman =
  Set.fromList
    [ Card R3 Spades
    , Card R4 Hearts
    , Card R4 Diamonds
    , Card R5 Hearts
    , Card R5 Clubs
    , Card R6 Spades
    , Card R6 Diamonds
    , Card R7 Diamonds
    , Card R7 Hearts
    , Card R9 Clubs
    , Card R9 Spades
    , Card RQ Diamonds
    , Card RQ Spades
    , Card RQ Clubs
    , Card RK Clubs
    , Card RK Diamonds
    , Card RK Spades
    , Card R2 Spades
    ]

-- | ♠A ♥A ♣10 ♦10
puzzleComputer :: Hand
puzzleComputer =
  Set.fromList
    [ Card RA Spades
    , Card RA Hearts
    , Card R10 Clubs
    , Card R10 Diamonds
    ]

puzzleState :: GameState
puzzleState = initialState puzzleHuman puzzleComputer
