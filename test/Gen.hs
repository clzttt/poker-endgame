{-# OPTIONS_GHC -Wno-orphans #-}

-- | QuickCheck 生成器与测试辅助。
module Gen
  ( fullDeck
  , genHand
  , genShape
  , genSmallNode
  , genSmallState
  , genWindow
  ) where

import Data.List (sortOn)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Test.QuickCheck

import Game.AI (Node (..), abstractHand)
import Game.Rules (allCombos)
import Game.Types

instance Arbitrary Rank where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary Suit where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary Card where
  arbitrary = Card <$> arbitrary <*> arbitrary

instance Arbitrary ComboShape where
  arbitrary = genShape

fullDeck :: [Card]
fullDeck = [Card r s | r <- allRanks, s <- allSuits]

-- | 小点数牌堆（3..9），让顺子更容易出现。
lowDeck :: [Card]
lowDeck = [c | c <- fullDeck, cardRank c <= R9]

-- | 只有两种花色的牌堆，让同花（以及同花顺）更容易出现。
twoSuitDeck :: [Card]
twoSuitDeck = [c | c <- fullDeck, cardSuit c `elem` [Hearts, Spades]]

genDeck :: Gen [Card]
genDeck = oneof [shuffle fullDeck, shuffle lowDeck, shuffle twoSuitDeck, shuffle twoSuitDeck]

-- | 最多 k 张的随机手牌。
genHand :: Int -> Gen Hand
genHand k = do
  deck <- genDeck
  n <- choose (0, k)
  pure (Set.fromList (take n deck))

genShape :: Gen ComboShape
genShape =
  oneof
    [ Single <$> arbitrary
    , Pair <$> arbitrary
    , Triple <$> arbitrary
    , do
        n <- choose (5, 8)
        top <- choose (n - 1, fromEnum RA)
        pure (Straight n (toEnum top))
    , do
        rs <- shuffle allRanks
        pure (Flush (sortOn Down (take 5 rs)))
    ]

-- | 双方各 1..k 张、互不重叠的小局面（压缩表示），桌面随机为空或某个牌型。
genSmallNode :: Int -> Gen Node
genSmallNode k = do
  deck <- genDeck
  n <- choose (1, k)
  m <- choose (1, k)
  let mine = take n deck
      theirs = take m (drop n deck)
  table <- frequency [(2, pure Nothing), (3, Just <$> genShape)]
  pure (Node (abstractHand mine) (abstractHand theirs) table)

-- | 具体的小局面：玩家行动；桌面为空，或是电脑用剩余牌打出的某一手。
genSmallState :: Int -> Int -> Gen GameState
genSmallState kh kc = do
  deck <- genDeck
  n <- choose (1, kh)
  m <- choose (1, kc)
  let human = Set.fromList (take n deck)
      computer = Set.fromList (take m (drop n deck))
      spare = Set.fromList (take 7 (drop (n + m) deck))
  table <- case allCombos spare of
    [] -> pure Nothing
    cs -> frequency [(2, pure Nothing), (3, (\c -> Just (Computer, c)) <$> elements cs)]
  pure (GameState human computer Human table)

-- | 随机搜索窗口 (α, β)，α < β，覆盖真实分值附近。
genWindow :: Gen (Int, Int)
genWindow = do
  a <- choose (-1001, 1000)
  b <- choose (a + 1, 1001)
  pure (a, b)
