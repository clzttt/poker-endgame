-- | 紧凑表示：52-bit 牌位图（每位一张具体的牌）与 13×4-bit 点数计数。
module Game.CardSet
  ( -- * 52-bit 位图
    CardSet
  , emptySet
  , cardIndex
  , indexCard
  , fromCards
  , toCards
  , setSize
  , memberSet
  , differenceSet
    -- * 点数计数（每个点数 4 bit，共 13 个点数）
  , Counts
  , emptyCounts
  , countOf
  , setCount
  , addCount
  , countsFromRanks
  , totalCount
  ) where

import Data.Bits (complement, popCount, setBit, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.List (foldl')
import Data.Word (Word64)

import Game.Types

-- | 第 i 位 = 第 i 张牌，i = 点数 × 4 + 花色。位序与 'Card' 的 'Ord' 一致。
newtype CardSet = CardSet Word64
  deriving (Eq, Ord, Show)

emptySet :: CardSet
emptySet = CardSet 0

cardIndex :: Card -> Int
cardIndex (Card r s) = fromEnum r * 4 + fromEnum s

indexCard :: Int -> Card
indexCard i = Card (toEnum (i `div` 4)) (toEnum (i `mod` 4))

fromCards :: [Card] -> CardSet
fromCards = CardSet . foldl' (\w c -> setBit w (cardIndex c)) 0

-- | 升序（先点数后花色）。
toCards :: CardSet -> [Card]
toCards (CardSet w) = [indexCard i | i <- [0 .. 51], testBit w i]

setSize :: CardSet -> Int
setSize (CardSet w) = popCount w

memberSet :: Card -> CardSet -> Bool
memberSet c (CardSet w) = testBit w (cardIndex c)

differenceSet :: CardSet -> CardSet -> CardSet
differenceSet (CardSet a) (CardSet b) = CardSet (a .&. complement b)

------------------------------------------------------------------------------

newtype Counts = Counts Word64
  deriving (Eq, Ord, Show)

emptyCounts :: Counts
emptyCounts = Counts 0

countOf :: Rank -> Counts -> Int
countOf r (Counts w) = fromIntegral ((w `shiftR` (4 * fromEnum r)) .&. 0xF)

-- | 设定某点数的张数（0..15）。
setCount :: Rank -> Int -> Counts -> Counts
setCount r n (Counts w) =
  Counts ((w .&. complement (0xF `shiftL` sh)) .|. (fromIntegral n `shiftL` sh))
  where
    sh = 4 * fromEnum r

addCount :: Rank -> Int -> Counts -> Counts
addCount r d c = setCount r (countOf r c + d) c

countsFromRanks :: [Rank] -> Counts
countsFromRanks = foldl' (\c r -> addCount r 1 c) emptyCounts

totalCount :: Counts -> Int
totalCount c = sum [countOf r c | r <- allRanks]
