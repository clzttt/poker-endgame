module Game.AISpec (spec) where

import qualified Data.Set as Set
import Test.Hspec
import Test.QuickCheck

import Game.AI
import Game.Engine
import Game.Puzzle
import Game.Rules (allCombos, legalMoves)
import Game.Types
import Gen

-- | 分值满足 fail-soft 语义：v ≤ α ⇒ 真值 ≤ v；v ≥ β ⇒ 真值 ≥ v；否则 v 即真值。
respectsWindow :: (Int, Int) -> Int -> Int -> Property
respectsWindow (a, b) v truth
  | v <= a = counterexample (show (v, truth, "fail-low")) (truth <= v)
  | v >= b = counterexample (show (v, truth, "fail-high")) (truth >= v)
  | otherwise = v === truth

-- | 不压缩、不剪枝、不缓存：直接在具体的牌上用 Engine 的规则穷举。
-- 用来验证 'AHand' 的压缩没有丢失任何信息。
concreteBrute :: GameState -> Int
concreteBrute gs = case outcome gs of
  Winner p -> if p == gsToMove gs then winScore else negate winScore
  Ongoing ->
    maximum
      [ stepBack (negate (concreteBrute g'))
      | mv <- legalMoves gs
      , Right g' <- [applyMove mv gs]
      ]

-- | 双方都按 bestMove 走到底，返回胜者与步数。
playOut :: TT -> GameState -> Int -> Either String (Player, Int)
playOut tt gs n = case outcome gs of
  Winner p -> Right (p, n)
  Ongoing -> case bestMove tt gs of
    Nothing -> Left "no move in an ongoing game"
    Just (mv, _, tt') -> applyMove mv gs >>= \gs' -> playOut tt' gs' (n + 1)

spec :: Spec
spec = do
  describe "score helpers" $ do
    it "unstep inverts stepBack on real scores" $
      property $ \k ->
        let v = (if even k then 1 else -1) * (winScore - abs k `mod` 500)
         in unstep (stepBack v) === v

  describe "hand compression (live-suit bitmap + dead-suit rank counts)" $ do
    it "abstractMoves equals compressing every concrete combo's result" $
      withMaxSuccess 500 $
        forAll (genHand 10) $ \hand ->
          let concrete =
                Set.fromList
                  [ (comboShape cb, abstractHand (Set.toList (hand `Set.difference` Set.fromList (comboCards cb))))
                  | cb <- allCombos hand
                  ]
           in Set.fromList (abstractMoves (abstractHand (Set.toList hand))) === concrete
    it "keeps the hand size" $
      forAll (genHand 13) $ \hand ->
        ahSize (abstractHand (Set.toList hand)) === Set.size hand
    it "search on compressed states equals brute force on concrete cards" $
      withMaxSuccess 200 $
        forAll (genSmallState 6 5) $ \gs ->
          exactScore (nodeOf gs) === concreteBrute gs

  describe "negamax with alpha-beta + transposition table" $ do
    it "agrees with brute-force minimax (full window)" $
      withMaxSuccess 300 $
        forAll (genSmallNode 5) $ \node ->
          exactScore node === bruteForce node

    it "respects arbitrary (alpha, beta) windows" $
      withMaxSuccess 300 $
        forAll (genSmallNode 5) $ \node ->
          forAll genWindow $ \w@(a, b) ->
            let (v, _) = negamaxWith a b emptyTT node
             in respectsWindow w v (bruteForce node)

    it "stays correct when one table is reused across many searches and windows" $
      withMaxSuccess 60 $
        forAll (vectorOf 12 ((,) <$> genSmallNode 5 <*> genWindow)) $ \jobs ->
          let go _ [] = []
              go tt ((node, w@(a, b)) : rest) =
                let (v, tt') = negamaxWith a b tt node
                 in respectsWindow w v (bruteForce node) : go tt' rest
           in conjoin (go emptyTT jobs)

    it "analyseNode returns the exact score and a move that achieves it" $
      withMaxSuccess 300 $
        forAll (genSmallNode 5) $ \node ->
          case analyseNode emptyTT node of
            Nothing -> property (isTerminal node)
            Just (an, _) ->
              let truth = bruteForce node
                  achieved =
                    [ stepBack (negate (bruteForce child))
                    | (m, child) <- children node
                    , m == anMove an
                    ]
               in anScore an === truth .&&. achieved === [truth]

    it "bestMove (concrete root) returns the exact score and a legal move" $
      withMaxSuccess 200 $
        forAll (genSmallState 6 5) $ \gs ->
          case bestMove emptyTT gs of
            Nothing -> property (outcome gs /= Ongoing)
            Just (mv, score, _) ->
              let truth = concreteBrute gs
               in score === truth
                    .&&. case applyMove mv gs of
                      Left err -> counterexample err False
                      Right g' -> stepBack (negate (concreteBrute g')) === truth

  describe "the built-in puzzle" $ do
    it "is solved, and the first suggested move is legal" $
      case bestMove emptyTT puzzleState of
        Nothing -> expectationFailure "no move"
        Just (mv, _, _) -> applyMove mv puzzleState `shouldSatisfy` either (const False) (const True)

    it "matches the independently verified result: human loses in 34 plies" $
      case bestMove emptyTT puzzleState of
        Nothing -> expectationFailure "no move"
        Just (_, score, _) -> do
          moverWins score `shouldBe` False
          pliesToEnd score `shouldBe` 34

    it "optimal self-play ends exactly as the solver predicted" $
      case bestMove emptyTT puzzleState of
        Nothing -> expectationFailure "no move"
        Just (_, score, tt) -> do
          let expectedWinner = if moverWins score then Human else Computer
          playOut tt puzzleState 0 `shouldBe` Right (expectedWinner, pliesToEnd score)

    it "the AI has an answer after every human opening move" $
      case bestMove emptyTT puzzleState of
        Nothing -> expectationFailure "no analysis"
        Just (_, _, tt) ->
          let afterOpenings = [g | mv <- legalMoves puzzleState, Right g <- [applyMove mv puzzleState]]
           in all (\g -> outcome g /= Ongoing || bestMove tt g /= Nothing) afterOpenings `shouldBe` True
