module Game.CardSetSpec (spec) where

import Data.List (nub, sort)
import Test.Hspec
import Test.QuickCheck

import Game.CardSet
import Game.Types
import Gen ()

spec :: Spec
spec = do
  describe "CardSet (52-bit bitmap)" $ do
    it "maps all 52 cards to distinct bits 0..51" $
      sort (map cardIndex [Card r s | r <- allRanks, s <- allSuits]) `shouldBe` [0 .. 51]
    it "indexCard inverts cardIndex" $
      property $ \c -> indexCard (cardIndex c) === c
    it "toCards . fromCards sorts and removes duplicates" $
      property $ \cs -> toCards (fromCards cs) === sort (nub cs)
    it "setSize counts distinct cards" $
      property $ \cs -> setSize (fromCards cs) === length (nub (cs :: [Card]))
    it "differenceSet removes exactly the given cards" $
      property $ \xs ys ->
        toCards (fromCards xs `differenceSet` fromCards ys) === sort (nub [c | c <- xs, c `notElem` ys])
    it "memberSet agrees with list membership" $
      property $ \c cs -> memberSet c (fromCards cs) === (c `elem` cs)

  describe "Counts (13 x 4-bit rank counts)" $ do
    it "countsFromRanks counts each rank" $
      property $ \rs ->
        let cs = countsFromRanks (take 12 rs)
         in conjoin [countOf r cs === length (filter (== r) (take 12 rs)) | r <- allRanks]
              .&&. totalCount cs === length (take 12 rs)
    it "addCount / setCount touch only their own rank" $
      property $ \r n ->
        let k = n `mod` 5
            cs = setCount r k emptyCounts
         in countOf r cs === k .&&. totalCount cs === k
