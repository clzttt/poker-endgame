module Game.EngineSpec (spec) where

import Data.Either (isLeft)
import qualified Data.Set as Set
import Test.Hspec

import Game.Engine
import Game.Puzzle
import Game.Rules
import Game.Types

mustClassify :: [Card] -> Combo
mustClassify cs = case classify cs of
  Just cb -> cb
  Nothing -> error ("test setup: not a combo: " ++ show cs)

play :: [Card] -> GameState -> Either String GameState
play cs = applyMove (Play (mustClassify cs))

-- | 玩家 3♠ 5♠ 9♥，电脑 4♦ K♣，玩家先出。
small :: GameState
small =
  initialState
    (Set.fromList [Card R3 Spades, Card R5 Spades, Card R9 Hearts])
    (Set.fromList [Card R4 Diamonds, Card RK Clubs])

spec :: Spec
spec = do
  describe "initialState" $ do
    it "the side with more cards leads (the puzzle: human 18 vs AI 4)" $ do
      gsToMove puzzleState `shouldBe` Human
      Set.size (gsHuman puzzleState) `shouldBe` 18
      Set.size (gsComputer puzzleState) `shouldBe` 4
    it "the computer leads when it has more cards" $
      gsToMove (initialState (Set.fromList [Card R3 Spades]) (Set.fromList [Card R4 Spades, Card R5 Spades]))
        `shouldBe` Computer
    it "the human leads on equal card counts" $
      gsToMove (initialState (Set.fromList [Card R3 Spades]) (Set.fromList [Card R4 Spades]))
        `shouldBe` Human
    it "starts with an empty table" $
      gsTable puzzleState `shouldBe` Nothing

  describe "applyMove" $ do
    it "cannot pass on a free lead" $
      applyMove Pass small `shouldSatisfy` isLeft
    it "a play hands the turn over and puts the combo on the table" $ do
      let Right g = play [Card R3 Spades] small
      gsToMove g `shouldBe` Computer
      fmap fst (gsTable g) `shouldBe` Just Human
      Set.member (Card R3 Spades) (gsHuman g) `shouldBe` False
    it "a pass clears the table and gives the other side a free lead" $ do
      let Right g1 = play [Card R9 Hearts] small
          Right g2 = applyMove Pass g1
      gsToMove g2 `shouldBe` Human
      gsTable g2 `shouldBe` Nothing
    it "the follower may beat instead of passing" $ do
      let Right g1 = play [Card R3 Spades] small
          Right g2 = play [Card RK Clubs] g1
      gsToMove g2 `shouldBe` Human
      fmap (comboShape . snd) (gsTable g2) `shouldBe` Just (Single RK)
    it "rejects a weaker combo" $ do
      let Right g1 = play [Card R5 Spades] small
      play [Card R4 Diamonds] g1 `shouldSatisfy` isLeft
    it "rejects a different combo type" $ do
      let Right g1 = play [Card R3 Spades] small
      checkPlay [Card R4 Diamonds, Card RK Clubs] g1 `shouldSatisfy` isLeft
    it "rejects cards that are not in the mover's hand" $
      play [Card RA Spades] small `shouldSatisfy` isLeft
    it "rejects triple with kicker via checkPlay" $
      checkPlay
        [Card RQ Diamonds, Card RQ Spades, Card RQ Clubs, Card R3 Spades]
        puzzleState
        `shouldSatisfy` isLeft

  describe "straight flush interpretation" $ do
    let sf = [Card r Hearts | r <- [R5 .. R9]]
    it "is played as a flush when following a lower flush" $ do
      let lowFlush = [Card r Spades | r <- [R3, R4, R6, R8, R9]]
          g =
            GameState
              { gsHuman = Set.fromList (sf ++ [Card R3 Clubs])
              , gsComputer = Set.fromList [Card RK Clubs]
              , gsToMove = Human
              , gsTable = Just (Computer, mustClassify lowFlush)
              }
      fmap comboShape (checkPlay sf g) `shouldBe` Right (Flush [R9, R8, R7, R6, R5])
    it "is played as a straight when following a lower straight" $ do
      let lowStraight = [Card R3 Spades, Card R4 Clubs, Card R5 Spades, Card R6 Clubs, Card R7 Spades]
          g =
            GameState
              { gsHuman = Set.fromList sf
              , gsComputer = Set.fromList [Card RK Clubs]
              , gsToMove = Human
              , gsTable = Just (Computer, mustClassify lowStraight)
              }
      fmap comboShape (checkPlay sf g) `shouldBe` Right (Straight 5 R9)
    it "is rejected when it beats neither interpretation" $ do
      let highFlush = [Card r Spades | r <- [R2, RK, RQ, R4, R3]]
          g =
            GameState
              { gsHuman = Set.fromList sf
              , gsComputer = Set.fromList [Card RK Clubs]
              , gsToMove = Human
              , gsTable = Just (Computer, mustClassify highFlush)
              }
      checkPlay sf g `shouldSatisfy` isLeft
    it "applyMove checks the combo's own shape, not a re-classification" $ do
      let lowFlush = [Card r Spades | r <- [R3, R4, R6, R8, R9]]
          g =
            GameState
              { gsHuman = Set.fromList sf
              , gsComputer = Set.fromList [Card RK Clubs]
              , gsToMove = Human
              , gsTable = Just (Computer, mustClassify lowFlush)
              }
          asStraight = mustClassify sf -- 第一种解读：顺子
      applyMove (Play asStraight) g `shouldSatisfy` isLeft

  describe "outcome" $ do
    it "is Ongoing at the start" $
      outcome puzzleState `shouldBe` Ongoing
    it "whoever empties their hand first wins" $ do
      let g0 = initialState (Set.fromList [Card R3 Spades]) (Set.fromList [Card R4 Spades, Card R5 Spades])
          -- 电脑 2 张先出 4，玩家用 ... 没有更大的单牌，只能 Pass
          Right g1 = play [Card R4 Spades] g0
          Right g2 = applyMove Pass g1
          Right g3 = play [Card R5 Spades] g2
      outcome g3 `shouldBe` Winner Computer
      applyMove Pass g3 `shouldSatisfy` isLeft

  describe "legalMoves" $ do
    it "offers no PASS on a free lead" $
      Pass `elem` legalMoves small `shouldBe` False
    it "always offers PASS when following" $ do
      let Right g1 = play [Card R3 Spades] small
      Pass `elem` legalMoves g1 `shouldBe` True
    it "only offers combos that beat the table" $ do
      let Right g1 = play [Card R5 Spades] small
      map (fmap comboShape . asPlay) (legalMoves g1) `shouldBe` [Just (Single RK), Nothing]
  where
    asPlay (Play cb) = Just cb
    asPlay Pass = Nothing
