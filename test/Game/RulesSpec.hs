module Game.RulesSpec (spec) where

import Control.Monad (filterM)
import qualified Data.Set as Set
import Test.Hspec
import Test.QuickCheck hiding (classify)

import Game.Puzzle (puzzleHuman)
import Game.Rules
import Game.Types
import Gen

shapeOf :: [Card] -> Maybe ComboShape
shapeOf = fmap comboShape . classify

shapesOf :: [Card] -> [ComboShape]
shapesOf = map comboShape . classifyAll

s, h, c, d :: Rank -> Card
s r = Card r Spades
h r = Card r Hearts
c r = Card r Clubs
d r = Card r Diamonds

key :: Combo -> (ComboShape, [Card])
key cb = (comboShape cb, comboCards cb)

spec :: Spec
spec = do
  describe "rank order (3 smallest, 2 largest)" $ do
    it "derives 3 as minBound and 2 as maxBound" $ do
      (minBound :: Rank) `shouldBe` R3
      (maxBound :: Rank) `shouldBe` R2
      R2 > RA `shouldBe` True
      RA > RK `shouldBe` True
    it "single 2 beats single A, and nothing beats a single 2" $ do
      canBeat (Single R2) (Single RA) `shouldBe` True
      any (\r -> canBeat (Single r) (Single R2)) allRanks `shouldBe` False
    it "single 3 beats nothing" $
      any (canBeat (Single R3) . Single) allRanks `shouldBe` False
    it "pair of 2 beats pair of A" $
      canBeat (Pair R2) (Pair RA) `shouldBe` True
    it "ignores suits: same rank never beats" $
      canBeat (Single RK) (Single RK) `shouldBe` False

  describe "singles and pairs" $ do
    it "any single card is a single" $
      shapeOf [h R7] `shouldBe` Just (Single R7)
    it "two cards of the same rank form a pair" $
      shapeOf [s RQ, d RQ] `shouldBe` Just (Pair RQ)
    it "two different ranks are not a pair" $
      shapeOf [s RQ, d RK] `shouldBe` Nothing
    it "the same card twice is rejected" $
      classify [s RQ, s RQ] `shouldBe` Nothing

  describe "triples cannot carry kickers" $ do
    it "accepts exactly three of a kind" $
      shapeOf [s RQ, d RQ, c RQ] `shouldBe` Just (Triple RQ)
    it "rejects triple + single (三带一)" $
      shapeOf [s RQ, d RQ, c RQ, s R3] `shouldBe` Nothing
    it "rejects triple + pair (三带二)" $
      shapeOf [s RK, d RK, c RK, h R4, d R4] `shouldBe` Nothing
    it "rejects four of a kind (no bombs)" $
      shapeOf [s RK, d RK, c RK, h RK] `shouldBe` Nothing

  describe "straights" $ do
    it "3-4-5-6-7 is a straight" $
      shapeOf [s R3, h R4, c R5, s R6, d R7] `shouldBe` Just (Straight 5 R7)
    it "order of input does not matter" $
      shapeOf [d R7, s R3, s R6, c R5, h R4] `shouldBe` Just (Straight 5 R7)
    it "four consecutive cards are not a straight" $
      shapeOf [s R3, h R4, c R5, s R6] `shouldBe` Nothing
    it "10-J-Q-K-A is the highest five-card straight" $
      shapeOf [s R10, h RJ, c RQ, s RK, d RA] `shouldBe` Just (Straight 5 RA)
    it "J-Q-K-A-2 is rejected (2 cannot be in a straight)" $
      shapeOf [s RJ, h RQ, c RK, s RA, d R2] `shouldBe` Nothing
    it "A-2-3-4-5 is rejected (no wrap-around)" $
      shapeOf [s RA, h R2, c R3, s R4, d R5] `shouldBe` Nothing
    it "a gap breaks the straight" $
      shapeOf [s R3, h R4, c R5, s R6, d R8] `shouldBe` Nothing
    it "a duplicated rank breaks the straight" $
      shapeOf [s R3, h R4, c R4, s R5, d R6, d R7] `shouldBe` Nothing
    it "the longest straight is 3..A (12 cards)" $
      shapeOf (zipWith Card [R3 .. RA] (cycle allSuits)) `shouldBe` Just (Straight 12 RA)
    it "a straight only beats a higher straight of the same length" $ do
      canBeat (Straight 5 R8) (Straight 5 R7) `shouldBe` True
      canBeat (Straight 5 R7) (Straight 5 R8) `shouldBe` False
      canBeat (Straight 6 RA) (Straight 5 R7) `shouldBe` False
      canBeat (Straight 5 RA) (Straight 6 R8) `shouldBe` False

  describe "flushes (exactly 5 cards of one suit)" $ do
    it "five non-consecutive spades form a flush, ranks stored high to low" $
      shapesOf [s R3, s R5, s R7, s R9, s RJ] `shouldBe` [Flush [RJ, R9, R7, R5, R3]]
    it "four cards of one suit are not a flush" $
      shapesOf [s R3, s R5, s R7, s R9] `shouldBe` []
    it "six cards of one suit are not a flush (fixed at 5)" $
      shapesOf [s R3, s R5, s R7, s R9, s RJ, s RK] `shouldBe` []
    it "mixed suits are not a flush" $
      shapesOf [s R3, s R5, s R7, s R9, h RJ] `shouldBe` []
    it "2 may be part of a flush" $
      shapesOf [s R2, s RK, s R9, s R6, s R3] `shouldBe` [Flush [R2, RK, R9, R6, R3]]
    it "a straight flush can be played as either a straight or a flush" $ do
      let sf = [h R5, h R6, h R7, h R8, h R9]
      shapesOf sf `shouldBe` [Straight 5 R9, Flush [R9, R8, R7, R6, R5]]
      shapeOf sf `shouldBe` Just (Straight 5 R9)
    it "flushes compare card by card from the highest" $ do
      canBeat (Flush [RK, RQ, R7, R6, R4]) (Flush [RK, RQ, R7, R6, R3]) `shouldBe` True
      canBeat (Flush [RK, RQ, R7, R6, R3]) (Flush [RK, RQ, R7, R6, R4]) `shouldBe` False
      canBeat (Flush [RA, R6, R5, R4, R3]) (Flush [RK, RQ, RJ, R10, R9]) `shouldBe` True
    it "2 is the highest rank inside flushes too" $
      canBeat (Flush [R2, R6, R5, R4, R3]) (Flush [RA, RK, RQ, RJ, R9]) `shouldBe` True
    it "equal ranks in different suits do not beat each other" $
      canBeat (Flush [RJ, R9, R7, R5, R3]) (Flush [RJ, R9, R7, R5, R3]) `shouldBe` False
    it "flush and straight never beat each other" $ do
      canBeat (Flush [R2, RA, RK, RQ, R9]) (Straight 5 R7) `shouldBe` False
      canBeat (Straight 5 RA) (Flush [R9, R7, R6, R5, R3]) `shouldBe` False
    it "the puzzle hand can make a diamond flush and spade flushes" $ do
      let flushes = [cb | cb <- allCombos puzzleHuman, isFlush (comboShape cb)]
          suits = Set.fromList [cardSuit x | cb <- flushes, x <- comboCards cb]
      suits `shouldBe` Set.fromList [Diamonds, Spades]
      -- 方块恰好 5 张 → 1 种；黑桃 6 张 → C(6,5) = 6 种
      length flushes `shouldBe` 7

  describe "combos only beat the same type" $ do
    it "pair does not beat single, single does not beat pair" $ do
      canBeat (Pair R3) (Single R3) `shouldBe` False
      canBeat (Single R2) (Pair R3) `shouldBe` False
    it "triple does not beat pair; straight does not beat single" $ do
      canBeat (Triple R2) (Pair R3) `shouldBe` False
      canBeat (Straight 5 RA) (Single R3) `shouldBe` False

  describe "properties" $ do
    it "canBeat is irreflexive" $
      property $ \x -> not (canBeat x x)
    it "canBeat is asymmetric" $
      property $ \x y -> not (canBeat x y && canBeat y x)
    it "canBeat is transitive" $
      property $ \x y z -> not (canBeat x y && canBeat y z) || canBeat x z
    it "canBeat on singles follows rank order exactly" $
      property $ \a b -> canBeat (Single a) (Single b) === (a > b)
    it "every legal interpretation of every subset appears in allCombos" $
      forAll (genHand 9) $ \hand ->
        let combos = Set.fromList (map key (allCombos hand))
            subsets = filterM (const [True, False]) (Set.toList hand)
         in conjoin
              [ counterexample (show (key cb)) (Set.member (key cb) combos)
              | sub <- subsets
              , cb <- classifyAll sub
              ]
    it "every combo from allCombos is a legal interpretation of its cards, from the hand" $
      forAll (genHand 10) $ \hand ->
        conjoin
          [ counterexample (show (key cb)) $
              comboShape cb `elem` shapesOf (comboCards cb)
                && all (`Set.member` hand) (comboCards cb)
          | cb <- allCombos hand
          ]
    it "allCombos has no duplicates" $
      forAll (genHand 10) $ \hand ->
        let ks = map key (allCombos hand) in length ks === Set.size (Set.fromList ks)
    it "shapeSize equals the number of cards" $
      forAll (genHand 10) $ \hand ->
        conjoin [shapeSize (comboShape cb) === length (comboCards cb) | cb <- allCombos hand]
  where
    isFlush (Flush _) = True
    isFlush _ = False
