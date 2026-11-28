-- | 残局精确求解：Negamax + Alpha-Beta 剪枝 + 置换表（Transposition Table）。
--
-- = 手牌的状态压缩（'AHand'）
-- 加入同花后，花色会影响合法出牌，但只在“还可能凑出同花”的花色上才有影响：
-- 手牌只会减少，所以某花色在手里不足 5 张，它就永远凑不成同花（“死花色”）。
-- 死花色的牌彼此之间只剩点数有意义，可以互换。于是一手牌表示为：
--
-- * 'ahLive'：活花色（手里 ≥5 张）的具体牌，52-bit 'Word64' 位图；
-- * 'ahDead'：死花色的牌，按点数计数（13×4 bit）。
--
-- 这样既保留了对同花有影响的花色信息，又把“只差在无关花色上”的局面合并成同一个键，
-- 置换表更小、命中更多。'abstractMoves' 直接在这种表示上生成走法，
-- 测试会验证它与“具体牌生成后再压缩”的结果完全一致。
--
-- = 分值
-- 以 /当前节点/ 的行动方为视角：
--
-- * 在 d 步（ply）后获胜：@winScore - d@
-- * 在 d 步后落败：@-(winScore - d)@
--
-- 置换表中存的分值一律是“距当前节点的剩余步数”，与该节点在搜索树中的深度无关，
-- 因此同一局面从不同深度命中缓存时分值一致。回溯到父节点时：
-- 取负，再让绝对值减 1（'stepBack'）；向子节点传递 α/β 窗口时做对应的逆变换（'unstep'）。
--
-- 对局一定会结束（每次 Pass 之后必须有人出牌，而出牌会减少手牌），不存在平局，分值不会为 0。
module Game.AI
  ( -- * 手牌压缩
    AHand (..)
  , abstractHand
  , ahSize
  , abstractMoves
    -- * 搜索节点
  , Node (..)
  , AMove (..)
  , nodeOf
  , children
  , concreteChildren
  , isTerminal
    -- * 分值
  , winScore
  , infinity
  , stepBack
  , unstep
  , moverWins
  , pliesToEnd
    -- * 置换表与搜索
  , TT
  , Bound (..)
  , Entry (..)
  , emptyTT
  , negamax
  , negamaxWith
  , exactScore
  , Analysis (..)
  , analyseNode
  , bestMove
    -- * 测试用的无剪枝参考实现
  , bruteForce
  ) where

import Control.Monad.Trans.State.Strict (State, gets, modify', runState)
import Data.List (foldl', partition, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Game.CardSet
import Game.Rules
import Game.Types

------------------------------------------------------------------------------
-- 手牌压缩

data AHand = AHand
  { ahLive :: !CardSet
  -- ^ 活花色（手里 ≥5 张）的具体牌
  , ahDead :: !Counts
  -- ^ 死花色的牌，只记每个点数几张
  }
  deriving (Eq, Ord, Show)

-- | 从具体的牌压缩。
abstractHand :: [Card] -> AHand
abstractHand cards = AHand (fromCards live) (countsFromRanks (map cardRank dead))
  where
    (live, dead) = partition (isLiveSuit cards . cardSuit) cards

isLiveSuit :: [Card] -> Suit -> Bool
isLiveSuit cards s = length (filter ((== s) . cardSuit) cards) >= flushLen

-- | 拿走牌后重新整理：张数跌破 5 的花色转为死花色。
renorm :: AHand -> AHand
renorm (AHand live dead) =
  AHand (fromCards kept) (foldl' (\c card -> addCount (cardRank card) 1 c) dead moved)
  where
    cs = toCards live
    (kept, moved) = partition (isLiveSuit cs . cardSuit) cs

ahSize :: AHand -> Int
ahSize (AHand l d) = setSize l + totalCount d

-- | 压缩表示上的全部出法（及出牌后剩下的手牌），已去重。
abstractMoves :: AHand -> [(ComboShape, AHand)]
abstractMoves (AHand live dead) = Set.toList (Set.fromList (straights ++ flushes ++ groups))
  where
    liveCards = toCards live
    liveAt r = [c | c <- liveCards, cardRank c == r]
    units r = length (liveAt r) + countOf r dead

    -- 从点数 r 取 k 张：j 张来自死花色（彼此等价，只记数量），其余是活花色里的具体牌
    pick k r =
      [ (r, ls, j)
      | j <- [0 .. min k (countOf r dead)]
      , ls <- choose (k - j) (liveAt r)
      ]

    remove picks =
      renorm
        ( AHand
            (live `differenceSet` fromCards (concat [ls | (_, ls, _) <- picks]))
            (foldl' (\c (r, _, j) -> addCount r (negate j) c) dead picks)
        )

    groups =
      [ (groupShape k r, remove [p])
      | r <- allRanks
      , k <- [1, 2, 3]
      , p <- pick k r
      ]

    straights =
      [ (Straight n top, remove picks)
      | n <- [maxStraightLen, maxStraightLen - 1 .. minStraightLen]
      , topI <- [n - 1 .. fromEnum RA]
      , let top = toEnum topI
      , let rs = [toEnum (topI - n + 1) .. top]
      , all (\r -> units r >= 1) rs
      , picks <- mapM (pick 1) rs
      ]

    flushes =
      [ (flushShape sub, renorm (AHand (live `differenceSet` fromCards sub) dead))
      | s <- allSuits
      , sub <- choose flushLen [c | c <- liveCards, cardSuit c == s]
      ]

------------------------------------------------------------------------------
-- 搜索节点

-- | 以行动方视角表示的抽象局面。
data Node = Node
  { nMover :: !AHand
  -- ^ 行动方手牌
  , nOpp :: !AHand
  -- ^ 对手手牌
  , nTable :: !(Maybe ComboShape)
  -- ^ 需要压的牌（一定是对手刚出的）；'Nothing' 表示自由出牌
  }
  deriving (Eq, Ord, Show)

-- | 抽象走法。出牌用“牌型 + 出完后剩下的手牌”唯一标识。
data AMove = APass | APlay !ComboShape !AHand
  deriving (Eq, Ord, Show)

nodeOf :: GameState -> Node
nodeOf gs =
  Node
    { nMover = abstractHand (Set.toList (handOf p gs))
    , nOpp = abstractHand (Set.toList (handOf (other p) gs))
    , nTable = comboShape . snd <$> gsTable gs
    }
  where
    p = gsToMove gs

-- | 对局是否已结束（某一方手牌为空）。
isTerminal :: Node -> Bool
isTerminal n = ahSize (nOpp n) == 0 || ahSize (nMover n) == 0

-- | 走法排序：出完后剩牌越少的越先试（一手出完直接获胜的排最前），Pass 放最后。
orderMoves :: [(m, Node)] -> [(m, Node)]
orderMoves = sortOn (ahSize . nOpp . snd)

-- | 全部后继局面（已切换为对手视角）。
children :: Node -> [(AMove, Node)]
children (Node me opp table) = orderMoves plays ++ passes
  where
    plays =
      [ (APlay s rest, Node opp rest (Just s))
      | (s, rest) <- abstractMoves me
      , maybe True (s `canBeat`) table
      ]
    passes = case table of
      Nothing -> []
      Just _ -> [(APass, Node opp me Nothing)]

-- | 根节点用的后继：直接枚举具体出法（带花色），子局面再压缩。
concreteChildren :: GameState -> [(Move, Node)]
concreteChildren gs = orderMoves plays ++ passes
  where
    p = gsToMove gs
    me = handOf p gs
    oppA = abstractHand (Set.toList (handOf (other p) gs))
    table = comboShape . snd <$> gsTable gs
    plays =
      [ (Play c, Node oppA (abstractHand (Set.toList (me `Set.difference` Set.fromList (comboCards c)))) (Just (comboShape c)))
      | c <- legalCombos me table
      ]
    passes = case table of
      Nothing -> []
      Just _ -> [(Pass, Node oppA (abstractHand (Set.toList me)) Nothing)]

------------------------------------------------------------------------------
-- 分值

winScore :: Int
winScore = 1000

-- | 搜索窗口的“无穷大”，远大于任何真实分值。
infinity :: Int
infinity = 1000000

-- | 子节点分值（已取负）回溯一层：距终局多了一步，绝对值减 1。
stepBack :: Int -> Int
stepBack s
  | s > 0 = s - 1
  | s < 0 = s + 1
  | otherwise = 0

-- | 'stepBack' 的逆：把父节点的窗口边界换算到子节点（取负之前）。
unstep :: Int -> Int
unstep s
  | s > 0 = s + 1
  | s < 0 = s - 1
  | otherwise = 0

moverWins :: Int -> Bool
moverWins = (> 0)

-- | 按双方最优走法，还要多少步（ply）结束。
pliesToEnd :: Int -> Int
pliesToEnd s = winScore - abs s

------------------------------------------------------------------------------
-- 置换表

data Bound
  = Exact
  -- ^ 精确值
  | Lower
  -- ^ 下界（发生过 β 截断）
  | Upper
  -- ^ 上界（所有走法都 ≤ α）
  deriving (Eq, Show)

data Entry = Entry
  { eValue :: !Int
  , eBound :: !Bound
  }
  deriving (Eq, Show)

type TT = Map.Map Node Entry

emptyTT :: TT
emptyTT = Map.empty

-- | Fail-soft negamax + Alpha-Beta + 置换表。
--
-- 返回值 v 满足：v ≤ α 时真值 ≤ v；v ≥ β 时真值 ≥ v；否则 v 就是真值。
negamax :: Int -> Int -> Node -> State TT Int
negamax alpha beta node
  | ahSize (nOpp node) == 0 = pure (negate winScore) -- 对手刚出完：行动方已输
  | ahSize (nMover node) == 0 = pure winScore
  | otherwise = do
      hit <- gets (Map.lookup node)
      case hit of
        Just (Entry v Exact) -> pure v
        Just (Entry v Lower) | v >= beta -> pure v
        Just (Entry v Upper) | v <= alpha -> pure v
        _ -> search
  where
    search = do
      best <- go alpha (negate infinity) (children node)
      let bound
            | best <= alpha = Upper
            | best >= beta = Lower
            | otherwise = Exact
      modify' (Map.insert node (Entry best bound))
      pure best

    go _ best [] = pure best
    go a best ((_, child) : rest) = do
      -- 父窗口 (a, beta) 换算到子节点：v = stepBack (-c)，
      -- v > a ⇔ c < -unstep a；v < beta ⇔ c > -unstep beta。
      c <- negamax (negate (unstep beta)) (negate (unstep a)) child
      let v = stepBack (negate c)
          best' = max best v
          a' = max a v
      best' `seq` if a' >= beta then pure best' else go a' best' rest

-- | 在给定置换表上以窗口 (α, β) 搜索。
negamaxWith :: Int -> Int -> TT -> Node -> (Int, TT)
negamaxWith a b tt n = runState (negamax a b n) tt

-- | 用全窗口求精确值（新的置换表）。
exactScore :: Node -> Int
exactScore = fst . negamaxWith (negate infinity) infinity emptyTT

------------------------------------------------------------------------------
-- 根节点：选出最优走法

-- | 根节点逐个子节点搜索并不断抬高 α：分值严格高于当前 α 的走法拿到的是精确值，
-- 其余走法只证明“不更好”。并列时取排序靠前的走法。
searchRoot :: [(m, Node)] -> State TT (Maybe (m, Int))
searchRoot = go (negate infinity) Nothing
  where
    go _ best [] = pure best
    go a best ((m, child) : rest) = do
      c <- negamax (negate (unstep infinity)) (negate (unstep a)) child
      let v = stepBack (negate c)
      if v > a
        then go v (Just (m, v)) rest
        else go a best rest

data Analysis = Analysis
  { anScore :: !Int
  -- ^ 当前行动方视角的精确分值
  , anMove :: !AMove
  -- ^ 达到该分值的走法
  }
  deriving (Eq, Show)

-- | 抽象局面上的根节点分析。对局已结束时返回 'Nothing'。
analyseNode :: TT -> Node -> Maybe (Analysis, TT)
analyseNode tt node
  | isTerminal node = Nothing
  | otherwise = case runState (searchRoot (children node)) tt of
      (Just (m, v), tt') -> Just (Analysis v m, tt')
      (Nothing, _) -> Nothing

-- | 当前行动方的最优具体走法（带花色）、精确分值，以及更新后的置换表。
bestMove :: TT -> GameState -> Maybe (Move, Int, TT)
bestMove tt gs
  | isTerminal (nodeOf gs) = Nothing
  | otherwise = case runState (searchRoot (concreteChildren gs)) tt of
      (Just (mv, v), tt') -> Just (mv, v, tt')
      (Nothing, _) -> Nothing

------------------------------------------------------------------------------

-- | 无剪枝、无缓存的完整 minimax（在压缩局面上），仅用于测试对照。
bruteForce :: Node -> Int
bruteForce node
  | ahSize (nOpp node) == 0 = negate winScore
  | ahSize (nMover node) == 0 = winScore
  | otherwise = maximum [stepBack (negate (bruteForce ch)) | (_, ch) <- children node]
