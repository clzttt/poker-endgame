-- | 纯数据类型：花色、点数、牌、牌型、走法与游戏状态。
--
-- 这里不包含任何规则逻辑；规则见 "Game.Rules"。
module Game.Types
  ( -- * 牌
    Suit (..)
  , Rank (..)
  , Card (..)
  , Hand
  , allRanks
  , allSuits
  , rankLabel
  , suitLabel
  , cardLabel
  , isRed
    -- * 牌型
  , ComboShape (..)
  , Combo
  , comboShape
  , comboCards
  , mkComboUnchecked
    -- * 对局
  , Player (..)
  , other
  , Move (..)
  , GameState (..)
  , handOf
  , setHand
  , Outcome (..)
  ) where

import Data.Set (Set)

-- | 花色。本游戏不比花色，花色只用于显示与区分具体的牌。
data Suit = Diamonds | Clubs | Hearts | Spades
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | 点数，派生的 'Ord' 即游戏大小：3 最小，2 最大。
data Rank = R3 | R4 | R5 | R6 | R7 | R8 | R9 | R10 | RJ | RQ | RK | RA | R2
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | 一张牌。'Ord' 先比点数再比花色，所以手牌按点数排序。
data Card = Card
  { cardRank :: !Rank
  , cardSuit :: !Suit
  }
  deriving (Eq, Ord, Show)

-- | 手牌。用 'Set' 表示，天然杜绝重复牌。
type Hand = Set Card

allRanks :: [Rank]
allRanks = [minBound .. maxBound]

allSuits :: [Suit]
allSuits = [minBound .. maxBound]

rankLabel :: Rank -> String
rankLabel r = case r of
  R3 -> "3"
  R4 -> "4"
  R5 -> "5"
  R6 -> "6"
  R7 -> "7"
  R8 -> "8"
  R9 -> "9"
  R10 -> "10"
  RJ -> "J"
  RQ -> "Q"
  RK -> "K"
  RA -> "A"
  R2 -> "2"

-- | ASCII 花色缩写（S/H/C/D），用于日志与文字提示。
suitLabel :: Suit -> String
suitLabel s = case s of
  Spades -> "S"
  Hearts -> "H"
  Clubs -> "C"
  Diamonds -> "D"

cardLabel :: Card -> String
cardLabel c = rankLabel (cardRank c) ++ suitLabel (cardSuit c)

isRed :: Suit -> Bool
isRed s = s == Hearts || s == Diamonds

-- | 牌型的“形状”：只保留比较大小所需的信息。
--
-- * 'Triple' 恰好 3 张，类型上无法表达“带牌”。
-- * @'Straight' n top@：n ≥ 5 张连续点数，最大一张为 top（top ≤ A，2 不进顺子）。
-- * @'Flush' ranks@：恰好 5 张同花色；ranks 为 5 个点数，从大到小排列。
--   列表的字典序比较正好就是“从大到小逐张比较”。
data ComboShape
  = Single !Rank
  | Pair !Rank
  | Triple !Rank
  | Straight !Int !Rank
  | Flush ![Rank]
  deriving (Eq, Ord, Show)

-- | 一手具体的牌：形状 + 实际打出的牌。
--
-- 构造器不导出；外部只能通过 'Game.Rules.classify' 得到合法的 'Combo'。
data Combo = MkCombo !ComboShape ![Card]
  deriving (Eq, Show)

comboShape :: Combo -> ComboShape
comboShape (MkCombo s _) = s

comboCards :: Combo -> [Card]
comboCards (MkCombo _ cs) = cs

-- | 不做检查的构造函数，仅供 "Game.Rules" 在完成校验后使用。
mkComboUnchecked :: ComboShape -> [Card] -> Combo
mkComboUnchecked = MkCombo

data Player = Human | Computer
  deriving (Eq, Ord, Enum, Bounded, Show)

other :: Player -> Player
other Human = Computer
other Computer = Human

data Move = Play Combo | Pass
  deriving (Eq, Show)

data GameState = GameState
  { gsHuman :: !Hand
  , gsComputer :: !Hand
  , gsToMove :: !Player
  , gsTable :: !(Maybe (Player, Combo))
  -- ^ 桌面上最近一手牌及出牌人；'Nothing' 表示当前玩家自由出牌。
  }
  deriving (Eq, Show)

handOf :: Player -> GameState -> Hand
handOf Human = gsHuman
handOf Computer = gsComputer

setHand :: Player -> Hand -> GameState -> GameState
setHand Human h gs = gs {gsHuman = h}
setHand Computer h gs = gs {gsComputer = h}

data Outcome = Ongoing | Winner Player
  deriving (Eq, Show)
