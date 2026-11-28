-- | 绘制：World -> Picture。花色用多边形和圆手绘，不依赖任何字体文件。
module GUI.Draw
  ( drawWorld
  , tableColor
  ) where

import qualified Data.Set as Set
import Graphics.Gloss

import Game.Engine (outcome)
import Game.Rules (describeShape)
import Game.Types
import GUI.App
import GUI.Layout

tableColor :: Color
tableColor = makeColorI 22 92 54 255

cream, gold, redInk, blackInk :: Color
cream = makeColorI 236 232 205 255
gold = makeColorI 255 205 40 255
redInk = makeColorI 200 30 40 255
blackInk = makeColorI 25 25 30 255

------------------------------------------------------------------------------
-- 文字（GLUT 矢量字体，只支持 ASCII）

-- | 每个字符的大致宽度（字体单位，字高约 100）。
charWidth :: Float
charWidth = 72

-- | 左对齐文字：(x, y) 是基线起点，size 是大致的像素字高。叠画几次让笔画更粗。
label :: Float -> Color -> (Float, Float) -> String -> Picture
label size col (x, y) s =
  color col $
    pictures
      [ translate (x + dx) (y + dy) (scale k k (text s))
      | (dx, dy) <- [(0, 0), (0.8, 0), (0, 0.8)]
      ]
  where
    k = size / 100

-- | 以 (x, y) 为中心的文字。
centered :: Float -> Color -> (Float, Float) -> String -> Picture
centered size col (x, y) s = label size col (x - w / 2, y - size / 2) s
  where
    w = fromIntegral (length s) * charWidth * size / 100

------------------------------------------------------------------------------
-- 花色与牌面

suitShape :: Suit -> Picture
suitShape Diamonds = polygon [(0, 18), (13, 0), (0, -18), (-13, 0)]
suitShape Hearts =
  pictures
    [ translate (-7) 4 (circleSolid 8)
    , translate 7 4 (circleSolid 8)
    , polygon [(-14.2, 1), (14.2, 1), (0, -17)]
    ]
suitShape Spades =
  pictures
    [ translate (-7) (-3) (circleSolid 8)
    , translate 7 (-3) (circleSolid 8)
    , polygon [(-14.2, -1), (14.2, -1), (0, 17)]
    , polygon [(-2, -6), (2, -6), (6, -17), (-6, -17)]
    ]
suitShape Clubs =
  pictures
    [ translate 0 8 (circleSolid 6.5)
    , translate (-8) (-2) (circleSolid 6.5)
    , translate 8 (-2) (circleSolid 6.5)
    , translate 0 1 (circleSolid 4)
    , polygon [(-2, 0), (2, 0), (6, -16), (-6, -16)]
    ]

-- | 一张牌（以原点为中心）。selected：被选中；hinted：提示高亮。
drawCard :: Bool -> Bool -> Card -> Picture
drawCard selected hinted (Card r s) =
  pictures
    [ color (withAlpha 0.35 black) (translate 3 (-3) (rectangleSolid cardW cardH))
    , color border (rectangleSolid cardW cardH)
    , color face (rectangleSolid (cardW - 6) (cardH - 6))
    , label 20 ink (-cardW / 2 + 7, cardH / 2 - 26) (rankLabel r)
    , translate (-cardW / 2 + 15) (cardH / 2 - 42) (color ink (scale 0.42 0.42 (suitShape s)))
    , translate 4 (-16) (color ink (scale 1.1 1.1 (suitShape s)))
    ]
  where
    ink = if isRed s then redInk else blackInk
    border
      | hinted = gold
      | selected = makeColorI 40 130 235 255
      | otherwise = greyN 0.35
    face = if selected then makeColorI 232 242 255 255 else white

------------------------------------------------------------------------------
-- 整个画面

drawWorld :: World -> Picture
drawWorld w =
  pictures $
    [ header
    , aiArea w
    , tableArea w
    , turnIndicator w
    , humanArea w
    , pictures [drawButton (buttonEnabled w b) b | b <- allButtons]
    , centered 15 cream (0, -75) (wMessage w)
    ]
      ++ overlay w

header :: Picture
header =
  pictures
    [ label 18 gold (-620, 328) "ENDGAME PUZZLE  -  empty your hand before the AI does"
    , label 12 cream (-620, 306) "3<4<5<6<7<8<9<10<J<Q<K<A<2 | single, pair, triple (no kickers), straight 5+ (no 2), flush of 5"
    ]

aiArea :: World -> Picture
aiArea w =
  pictures $
    label 18 cream (-620, aiRowY - 8) ("AI: " ++ show (length cards) ++ " cards")
      : [translate x aiRowY (drawCard False False c) | (x, c) <- zip (rowXs 80 (length cards)) cards]
  where
    cards = Set.toAscList (gsComputer (wGame w))

tableArea :: World -> Picture
tableArea w =
  pictures $
    [ color (withAlpha 0.22 black) (translate 0 tableRowY (rectangleSolid 760 150))
    , centered 16 cream (0, 108) title
    ]
      ++ [translate x tableRowY (drawCard False False c) | (x, c) <- zip (rowXs 50 (length cards)) cards]
  where
    g = wGame w
    (title, cards) = case gsTable g of
      Nothing ->
        ( "Table is empty - " ++ (if gsToMove g == Human then "you lead" else "AI leads")
        , []
        )
      Just (p, c) ->
        ( (if p == Human then "You" else "AI") ++ " played " ++ describeShape (comboShape c)
        , comboCards c
        )

turnIndicator :: World -> Picture
turnIndicator w = case outcome g of
  Winner _ -> blank
  Ongoing
    | gsToMove g == Human ->
        pictures
          [ label 20 gold (-620, 30) "YOUR TURN"
          , label 13 cream (-620, 8) (if gsTable g == Nothing then "(free lead)" else "(beat it or pass)")
          ]
    | otherwise -> label 20 cream (-620, 30) "AI thinking..."
  where
    g = wGame w

humanArea :: World -> Picture
humanArea w =
  pictures $
    label 18 cream (-620, -105) ("YOU: " ++ show (length cards) ++ " cards")
      : zipWith drawAt cards (humanCardCenters raised)
  where
    cards = humanCards w
    sel = wSelected w
    hinted = hintCards w
    raised = map (`Set.member` sel) cards
    drawAt c (x, y) = translate x y (drawCard (Set.member c sel) (Set.member c hinted) c)

drawButton :: Bool -> Button -> Picture
drawButton enabled b =
  translate x y $
    pictures
      [ color (if enabled then fill else greyN 0.45) (rectangleSolid bw bh)
      , color (greyN 0.1) (rectangleWire bw bh)
      , centered 20 (if enabled then white else greyN 0.7) (0, 0) (buttonLabel b)
      ]
  where
    (x, y) = buttonCenter b
    (bw, bh) = buttonSize
    fill = case b of
      BtnPlay -> makeColorI 40 140 70 255
      BtnPass -> makeColorI 175 115 30 255
      BtnHint -> makeColorI 60 100 185 255
      BtnRestart -> makeColorI 155 50 50 255

overlay :: World -> [Picture]
overlay w = case outcome (wGame w) of
  Ongoing -> []
  Winner p ->
    [ color (withAlpha 0.78 black) (translate 0 tableRowY (rectangleSolid 1280 170))
    , centered
        56
        (if p == Human then gold else makeColorI 255 120 120 255)
        (0, tableRowY + 22)
        (if p == Human then "YOU WIN!" else "AI WINS")
    , centered 18 white (0, tableRowY - 45) "Click RESTART (or press R) to try again"
    ]
