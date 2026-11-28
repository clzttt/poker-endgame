-- | 入口：无参数时启动图形界面；@--self-test@ 时用求解器把残局完整走一遍并以退出码报告（供 CI 冒烟测试）。
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.Map.Strict as Map
import Graphics.Gloss (Display (InWindow), play)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, stdout)

import Game.AI (TT, bestMove, emptyTT, moverWins, pliesToEnd)
import Game.Engine (applyMove, describeMove, outcome)
import Game.Puzzle (puzzleState)
import Game.Types
import GUI.App (handleEvent, initialWorld, stepWorld)
import GUI.Draw (drawWorld, tableColor)
import GUI.Layout (windowHeight, windowWidth)

main :: IO ()
main = do
  args <- getArgs
  if "--self-test" `elem` args then selfTest else runGui

-- | 开窗前先把残局整棵树求解一遍，之后每一步都是查表级的响应。
warmUp :: TT
warmUp = maybe emptyTT (\(_, _, tt) -> tt) (bestMove emptyTT puzzleState)

runGui :: IO ()
runGui = do
  tt <- evaluate warmUp
  play
    (InWindow "Poker Endgame" (windowWidth, windowHeight) (60, 40))
    tableColor
    60
    (initialWorld tt)
    drawWorld
    handleEvent
    stepWorld

-- | 以 -optl-mwindows 编译时可能没有可写的 stdout，输出失败时忽略。
say :: String -> IO ()
say s = do
  r <- try (putStrLn s >> hFlush stdout) :: IO (Either SomeException ())
  either (const (pure ())) pure r

selfTest :: IO ()
selfTest = do
  say "poker-endgame self-test: solving the built-in puzzle"
  case bestMove emptyTT puzzleState of
    Nothing -> say "FAILED: no move found" >> exitFailure
    Just (_, score, tt) -> do
      say ("Transposition table entries: " ++ show (Map.size tt))
      say
        ( "Human (to move) "
            ++ (if moverWins score then "WINS" else "LOSES")
            ++ " with perfect play, in "
            ++ show (pliesToEnd score)
            ++ " plies"
        )
      ok <- playOut tt puzzleState (1 :: Int)
      if ok then say "self-test OK" >> exitSuccess else exitFailure
  where
    playOut tt gs n = case outcome gs of
      Winner p -> say ("Winner: " ++ show p) >> pure True
      Ongoing -> case bestMove tt gs of
        Nothing -> say "FAILED: no move in an ongoing game" >> pure False
        Just (mv, _, tt') -> do
          say (show n ++ ". " ++ show (gsToMove gs) ++ ": " ++ describeMove mv)
          case applyMove mv gs of
            Left err -> say ("FAILED: illegal move: " ++ err) >> pure False
            Right gs' -> playOut tt' gs' (n + 1)
