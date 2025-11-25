{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wall -Werror #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module KnightsTourWholemeal where

import Control.Monad (mfilter)
import Data.Foldable (find)
import Data.List (intercalate)
import Data.Maybe (fromMaybe, mapMaybe)
import Text.Printf (printf)
import Prelude hiding (init)

data KnightPos = KnightPos {x :: Int, y :: Int} deriving (Show, Eq)

data KnightMove
  = TopLeft
  | TopRight
  | RightTop
  | RightBottom
  | BottomRight
  | BottomLeft
  | LeftBottom
  | LeftTop
  deriving (Enum, Bounded, Show, Eq)

allKnightMoves :: [KnightMove]
allKnightMoves = [minBound .. maxBound]

data Board = Board {width :: Int, height :: Int} deriving (Show, Eq)

data TourState = TourState
  { board :: Board
  , visited :: [KnightPos]
  , moves :: [KnightMove]
  , current :: KnightPos
  }

tour :: Board -> KnightPos -> Maybe [KnightMove]
tour board pos =
  let
    init = initState board pos
    finalState = find isComplete (allStatesFrom init)
   in
    fmap getMoves finalState

allStatesFrom :: TourState -> [TourState]
allStatesFrom state =
  let
    next = nextStates state
    allTheRest = concatMap allStatesFrom next
   in
    state : allTheRest

initState :: Board -> KnightPos -> TourState
initState board pos = TourState{board, visited = [pos], moves = [], current = pos}

nextStates :: TourState -> [TourState]
nextStates state = mapMaybe (moveState state) allKnightMoves

getMoves = reverse . moves

moveState :: TourState -> KnightMove -> Maybe TourState
moveState state@TourState{board, visited, moves, current} move = newState
 where
  newPos = singleMove board current move
  newPosUnique = mfilter (unvisitedPos state) newPos
  updateState pos = state{visited = pos : visited, moves = move : moves, current = pos}
  newState = fmap updateState newPosUnique

unvisitedPos :: TourState -> KnightPos -> Bool
unvisitedPos state pos = pos `notElem` visited state

singleMove :: Board -> KnightPos -> KnightMove -> Maybe KnightPos
singleMove board pos move = maybeValue (inBounds board) newPos
 where
  newPos = makeMove pos move

plusDelta :: KnightPos -> (Int, Int) -> KnightPos
plusDelta KnightPos{x, y} (dx, dy) = KnightPos{x = x + dx, y = y + dy}

inBounds :: Board -> KnightPos -> Bool
inBounds Board{..} KnightPos{..} = x >= 0 && x < width && y >= 0 && y < height

-- it would be nice to have a formula for this...
moveToDelta :: KnightMove -> (Int, Int)
moveToDelta TopLeft = (-2, -1)
moveToDelta TopRight = (2, -1)
moveToDelta RightTop = (1, -2)
moveToDelta RightBottom = (1, 2)
moveToDelta BottomRight = (2, 1)
moveToDelta BottomLeft = (-2, 1)
moveToDelta LeftBottom = (-1, 2)
moveToDelta LeftTop = (-1, -2)

makeMove pos move = pos `plusDelta` moveToDelta move

isComplete :: TourState -> Bool
isComplete TourState{board, visited} =
  boardSize board == length visited

boardSize board = width board * height board

maybeValue :: (a -> Bool) -> a -> Maybe a
maybeValue p x = if p x then Just x else Nothing

visualizeTour :: Board -> KnightPos -> [KnightMove] -> IO ()
visualizeTour board startPos moves = putStrLn $ buildVisualization board startPos moves

buildVisualization :: Board -> KnightPos -> [KnightMove] -> String
buildVisualization board startPos moves = unlines allLines
 where
  positions = reconstructPositions startPos moves
  reconstructPositions = scanl makeMove
  boardGrid = buildBoard board
  positionsMap = zip positions [(0 :: Int) ..]

  buildBoard Board{width, height} =
    [[findPosition x y | x <- [0 .. (width - 1)]] | y <- [0 .. (height - 1)]]

  findPosition x y = fromMaybe (-1) $ lookup (KnightPos{x, y}) positionsMap

  separator = replicate (width board * 4 + 1) '='
  boardRows = map formatRow boardGrid

  allLines = "" : "Knight's Tour (visit order):" : separator : boardRows ++ [separator]

  formatRow row = "|" ++ intercalate "|" (map formatCell row) ++ "|"
  formatCell = printf "%3d"

main :: IO ()
main = do
  let board = Board 5 5
      startPos = KnightPos 0 0
  putStrLn $ "Solving " ++ show (width board) ++ "x" ++ show (height board) ++ " Knight's Tour starting from " ++ show startPos ++ "..."
  let result = tour board startPos
  maybe (putStrLn "No solution found") (visualizeTour board startPos) result
