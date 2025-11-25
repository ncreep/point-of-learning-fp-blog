{-# OPTIONS_GHC -Wall -Werror #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module KnightsTourSimple where

import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Text.Printf (printf)

data KnightMove
  = UpRight
  | RightUp
  | RightDown
  | DownRight
  | DownLeft
  | LeftDown
  | LeftUp
  | UpLeft
  deriving (Show, Eq)

moveValue :: KnightMove -> (Int, Int)
moveValue UpRight = (2, 1)
moveValue RightUp = (1, 2)
moveValue RightDown = (1, -2)
moveValue DownRight = (2, -1)
moveValue DownLeft = (-2, -1)
moveValue LeftDown = (-1, -2)
moveValue LeftUp = (-1, 2)
moveValue UpLeft = (-2, 1)

allMoves :: [KnightMove]
allMoves = [UpRight, RightUp, RightDown, DownRight, DownLeft, LeftDown, LeftUp, UpLeft]

type Position = (Int, Int)

solveKnightsTour :: Int -> Position -> Maybe [KnightMove]
solveKnightsTour n startPos =
  let visited = [startPos]
      moves = []
      (startRow, startCol) = startPos
   in tour n visited moves startRow startCol

tour :: Int -> [Position] -> [KnightMove] -> Int -> Int -> Maybe [KnightMove]
tour n visited moves row col =
  if length visited == n * n
    then Just moves
    else go allMoves
 where
  go [] = Nothing
  go (knightMove : rest) =
    let (dx, dy) = moveValue knightMove
        nextRow = row + dx
        nextCol = col + dy
        nextPos = (nextRow, nextCol)
     in if isValid n visited nextRow nextCol
          then
            let newVisited = visited ++ [nextPos]
                newMoves = moves ++ [knightMove]
                result = tour n newVisited newMoves nextRow nextCol
             in case result of
                  Just solution -> Just solution
                  Nothing -> go rest
          else go rest

isValid :: Int -> [Position] -> Int -> Int -> Bool
isValid n visited row col =
  row >= 0
    && row < n
    && col >= 0
    && col < n
    && notElem (row, col) visited

visualizeTour :: Int -> Position -> [KnightMove] -> IO ()
visualizeTour n startPos moves = putStrLn $ buildVisualization n startPos moves

buildVisualization :: Int -> Position -> [KnightMove] -> String
buildVisualization n startPos moves = unlines allLines
 where
  positions = reconstructPositions startPos moves
  positionsMap = zip positions [0 :: Int ..]
  board = buildBoard n
  separator = replicate (n * 4 + 1) '='
  boardRows = map formatRow board
  allLines = "" : "Knight's Tour (visit order):" : separator : boardRows ++ [separator]

  applyMove currentPos move = (x + dx, y + dy)
   where
    (dx, dy) = moveValue move
    (x, y) = currentPos

  reconstructPositions = scanl applyMove

  buildBoard size =
    [[findPosition row col positionsMap | col <- [0 .. size - 1]] | row <- [0 .. size - 1]]

  findPosition row col positionsMap = fromMaybe (-1) $ lookup (row, col) positionsMap

  formatRow row = "|" ++ intercalate "|" (map formatCell row) ++ "|"

  formatCell = printf "%3d"

main :: IO ()
main = do
  let n = 5
      startPos = (0, 0)
  putStrLn $ "Solving " ++ show n ++ "x" ++ show n ++ " Knight's Tour starting from " ++ show startPos ++ "..."
  let result = solveKnightsTour n startPos
  maybe (putStrLn "No solution found") (visualizeTour n startPos) result
