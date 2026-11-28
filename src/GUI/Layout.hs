-- | 界面布局与点击命中，纯几何计算（不依赖 gloss，便于单元测试）。
--
-- 坐标系与 gloss 一致：原点在窗口中心，y 轴向上。
module GUI.Layout
  ( windowWidth
  , windowHeight
  , cardW
  , cardH
  , humanRowY
  , raiseAmount
  , aiRowY
  , tableRowY
  , rowXs
  , humanCardCenters
  , Button (..)
  , allButtons
  , buttonCenter
  , buttonSize
  , buttonLabel
  , hitButton
  , hitCard
  ) where

windowWidth, windowHeight :: Int
windowWidth = 1280
windowHeight = 720

cardW, cardH :: Float
cardW = 72
cardH = 104

humanRowY, raiseAmount, aiRowY, tableRowY :: Float
humanRowY = -205
raiseAmount = 28
aiRowY = 225
tableRowY = 20

-- | n 张牌横向居中排列时各牌中心的 x 坐标；pref 为理想间距，总宽超限时自动收紧。
rowXs :: Float -> Int -> [Float]
rowXs pref n
  | n <= 0 = []
  | n == 1 = [0]
  | otherwise = [start + fromIntegral i * step | i <- [0 .. n - 1]]
  where
    maxSpan = 1160
    step = min pref ((maxSpan - cardW) / fromIntegral (n - 1))
    start = negate (step * fromIntegral (n - 1)) / 2

-- | 玩家手牌中心坐标；被选中的牌上移。
humanCardCenters :: [Bool] -> [(Float, Float)]
humanCardCenters raised =
  zipWith
    (\x r -> (x, humanRowY + (if r then raiseAmount else 0)))
    (rowXs 60 (length raised))
    raised

data Button = BtnPlay | BtnPass | BtnHint | BtnRestart
  deriving (Eq, Show, Enum, Bounded)

allButtons :: [Button]
allButtons = [minBound .. maxBound]

buttonSize :: (Float, Float)
buttonSize = (170, 46)

buttonCenter :: Button -> (Float, Float)
buttonCenter b = (x, -315)
  where
    x = case b of
      BtnPlay -> -300
      BtnPass -> -100
      BtnHint -> 100
      BtnRestart -> 300

buttonLabel :: Button -> String
buttonLabel b = case b of
  BtnPlay -> "PLAY"
  BtnPass -> "PASS"
  BtnHint -> "HINT"
  BtnRestart -> "RESTART"

hitButton :: (Float, Float) -> Maybe Button
hitButton (px, py) = case filter inside allButtons of
  (b : _) -> Just b
  [] -> Nothing
  where
    (bw, bh) = buttonSize
    inside b =
      let (cx, cy) = buttonCenter b
       in abs (px - cx) <= bw / 2 && abs (py - cy) <= bh / 2

-- | 点中了第几张手牌。牌有重叠，右边的牌画在上层，所以从右往左找。
hitCard :: [Bool] -> (Float, Float) -> Maybe Int
hitCard raised (px, py) =
  case [i | (i, (cx, cy)) <- reverse (zip [0 :: Int ..] (humanCardCenters raised)), inside cx cy] of
    (i : _) -> Just i
    [] -> Nothing
  where
    inside cx cy = abs (px - cx) <= cardW / 2 && abs (py - cy) <= cardH / 2
