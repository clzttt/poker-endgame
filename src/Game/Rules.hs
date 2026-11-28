-- | 规则：牌型识别、压制判定、合法出牌枚举。全部是纯函数。
--
-- 合法牌型：单牌、对子、三条（不可带牌）、顺子（≥5 张连续，2 不进顺子）、
-- 同花（恰好 5 张同花色）。只能用同牌型压制：
--
-- * 单牌 / 对子 / 三条：比点数；
-- * 顺子：张数相同才能压，比最大一张；
-- * 同花：只能压同花，从大到小逐张比较点数。
--
-- 同花与顺子不互压。5 张同花色的连续牌（同花顺）既可以当顺子也可以当同花出，
-- 所以 'classifyAll' 可能返回两种解读。不比花色。
module Game.Rules
  ( -- * 常量
    minStraightLen
  , maxStraightLen
  , flushLen
    -- * 牌型
  , isStraightRanks
  , isFlushCards
  , groupShape
  , flushShape
  , classifyAll
  , classify
  , canBeat
  , shapeRanks
  , shapeSize
  , describeShape
    -- * 合法出牌
  , choose
  , allCombos
  , legalCombos
  , legalMoves
  ) where

import Data.List (intercalate, nub, sort, sortOn)
import Data.Maybe (listToMaybe, maybeToList)
import Data.Ord (Down (..))
import qualified Data.Set as Set

import Game.Types

minStraightLen :: Int
minStraightLen = 5

-- | 最长顺子 3..A。
maxStraightLen :: Int
maxStraightLen = fromEnum RA + 1

flushLen :: Int
flushLen = 5

-- | 是否构成顺子：至少 5 张、互不重复且连续、不含 2。
isStraightRanks :: [Rank] -> Bool
isStraightRanks rs =
  length s >= minStraightLen
    && R2 `notElem` s
    && and (zipWith consecutive s (drop 1 s))
  where
    s = sort rs
    consecutive a b = fromEnum b == fromEnum a + 1

-- | 是否构成同花：恰好 5 张、花色全部相同（点数是否连续不限）。
isFlushCards :: [Card] -> Bool
isFlushCards cs = case map cardSuit cs of
  ss@(s : _) -> length ss == flushLen && all (== s) ss
  [] -> False

-- | 同点数的 k 张（k = 1, 2, 3）。
groupShape :: Int -> Rank -> ComboShape
groupShape 1 r = Single r
groupShape 2 r = Pair r
groupShape _ r = Triple r

flushShape :: [Card] -> ComboShape
flushShape cs = Flush (sortOn Down (map cardRank cs))

-- | 按点数识别（单牌 / 对子 / 三条 / 顺子）。
rankShape :: [Rank] -> Maybe ComboShape
rankShape rs = case sort rs of
  [a] -> Just (Single a)
  [a, b] | a == b -> Just (Pair a)
  [a, b, c] | a == b && b == c -> Just (Triple a)
  s | isStraightRanks s -> Just (Straight (length s) (last s))
  _ -> Nothing

-- | 一组具体的牌的全部合法解读：0 个（非法，例如三带一、四张）、
-- 1 个，或 2 个（同花顺：先顺子后同花）。牌不能重复。
classifyAll :: [Card] -> [Combo]
classifyAll cards
  | length (nub cards) /= length cards = []
  | otherwise = map (\s -> mkComboUnchecked s sorted) shapes
  where
    sorted = sort cards
    shapes =
      maybeToList (rankShape (map cardRank cards))
        ++ [flushShape cards | isFlushCards cards]

-- | 第一种解读（同花顺时为顺子）。
classify :: [Card] -> Maybe Combo
classify = listToMaybe . classifyAll

-- | @canBeat new old@：new 能否压住 old。
canBeat :: ComboShape -> ComboShape -> Bool
canBeat (Single a) (Single b) = a > b
canBeat (Pair a) (Pair b) = a > b
canBeat (Triple a) (Triple b) = a > b
canBeat (Straight n a) (Straight m b) = n == m && a > b
canBeat (Flush as) (Flush bs) = as > bs -- 两个降序列表的字典序 = 从大到小逐张比
canBeat _ _ = False

-- | 该牌型包含的点数（含重复）。
shapeRanks :: ComboShape -> [Rank]
shapeRanks (Single r) = [r]
shapeRanks (Pair r) = [r, r]
shapeRanks (Triple r) = [r, r, r]
shapeRanks (Straight n top) = [toEnum (fromEnum top - n + 1) .. top]
shapeRanks (Flush rs) = rs

shapeSize :: ComboShape -> Int
shapeSize = length . shapeRanks

describeShape :: ComboShape -> String
describeShape (Single r) = "single " ++ rankLabel r
describeShape (Pair r) = "pair of " ++ rankLabel r
describeShape (Triple r) = "triple " ++ rankLabel r
describeShape s@(Straight _ top) = case shapeRanks s of
  (lo : _) -> "straight " ++ rankLabel lo ++ "-" ++ rankLabel top
  [] -> "straight"
describeShape (Flush rs) = "flush " ++ intercalate "-" (map rankLabel rs)

------------------------------------------------------------------------------
-- 合法出牌

-- | 从列表中取 k 个元素的全部组合（保持原有顺序）。
choose :: Int -> [a] -> [[a]]
choose 0 _ = [[]]
choose _ [] = []
choose k (x : xs) = map (x :) (choose (k - 1) xs) ++ choose k xs

-- | 手里能打出的全部具体出法（花色不同即视为不同出法）。
-- 顺序：顺子（长的在前）→ 同花 → 三条 → 对子 → 单牌。
allCombos :: Hand -> [Combo]
allCombos hand = straights ++ flushes ++ groups 3 ++ groups 2 ++ groups 1
  where
    cards = Set.toAscList hand
    atRank r = [c | c <- cards, cardRank c == r]
    groups k =
      [ mkComboUnchecked (groupShape k r) sub
      | r <- allRanks
      , sub <- choose k (atRank r)
      ]
    straights =
      [ mkComboUnchecked (Straight n top) pick
      | n <- [maxStraightLen, maxStraightLen - 1 .. minStraightLen]
      , topI <- [n - 1 .. fromEnum RA]
      , let top = toEnum topI
      , let rs = [toEnum (topI - n + 1) .. top]
      , all (not . null . atRank) rs
      , pick <- mapM atRank rs
      ]
    flushes =
      [ mkComboUnchecked (flushShape sub) sub
      | s <- allSuits
      , sub <- choose flushLen [c | c <- cards, cardSuit c == s]
      ]

-- | 面对桌面（'Nothing' 为自由出牌）时可以打出的全部出法，不含 Pass。
legalCombos :: Hand -> Maybe ComboShape -> [Combo]
legalCombos hand Nothing = allCombos hand
legalCombos hand (Just old) = filter ((`canBeat` old) . comboShape) (allCombos hand)

-- | 当前玩家的全部合法走法。自由出牌时不能 Pass。
legalMoves :: GameState -> [Move]
legalMoves gs = case gsTable gs of
  Nothing -> plays
  Just _ -> plays ++ [Pass]
  where
    plays = map Play (legalCombos (handOf (gsToMove gs) gs) (comboShape . snd <$> gsTable gs))
