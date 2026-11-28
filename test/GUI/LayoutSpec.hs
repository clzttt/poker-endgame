module GUI.LayoutSpec (spec) where

import Test.Hspec

import GUI.Layout

spec :: Spec
spec = do
  describe "rowXs" $ do
    it "centres a row around x = 0" $ do
      let xs = rowXs 60 18
      length xs `shouldBe` 18
      abs (head xs + last xs) < 0.001 `shouldBe` True
    it "keeps 18 cards inside the window" $ do
      let xs = rowXs 60 18
      head xs - cardW / 2 > negate (fromIntegral windowWidth / 2) `shouldBe` True
      last xs + cardW / 2 < fromIntegral windowWidth / 2 `shouldBe` True

  describe "hitCard" $ do
    let flags = replicate 18 False
        centers = humanCardCenters flags
    it "hits the last card at its centre" $
      hitCard flags (last centers) `shouldBe` Just 17
    it "hits a covered card on its visible left strip" $ do
      let (x, y) = centers !! 5
      hitCard flags (x - cardW / 2 + 3, y) `shouldBe` Just 5
    it "misses empty table space" $
      hitCard flags (0, 300) `shouldBe` Nothing
    it "follows a raised (selected) card upward" $ do
      let raised = replicate 3 False ++ [True] ++ replicate 14 False
          (x, y) = humanCardCenters raised !! 3
      y > humanRowY `shouldBe` True
      hitCard raised (x - cardW / 2 + 3, y + cardH / 2 - 3) `shouldBe` Just 3

  describe "hitButton" $ do
    it "finds every button at its centre" $
      map (hitButton . buttonCenter) allButtons `shouldBe` map Just allButtons
    it "misses outside the buttons" $
      hitButton (0, 0) `shouldBe` Nothing
