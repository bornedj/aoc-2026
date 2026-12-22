module DayFive where

import Data.Map.Strict qualified as Map
import qualified Data.Bifunctor
data Trace = Obstruction | Damaged | Vertical | Horizontal | BelowAndRight | BelowAndLeft | AboveAndRight | AboveAndLeft 
  deriving (Show, Eq)

type PrintTime = Int

basePrintTime :: Trace -> PrintTime
basePrintTime t = case t of
  Vertical -> 2
  Horizontal -> 3
  BelowAndRight -> 5
  BelowAndLeft -> 7
  AboveAndRight -> 11
  AboveAndLeft -> 13
    

parseTraces :: Char -> Maybe Trace
parseTraces c = case c of
  '#' -> Just Obstruction
  '.' -> Just Damaged
  '|' -> Just Vertical
  '-' -> Just Horizontal
  'F' -> Just BelowAndRight
  '7' -> Just BelowAndLeft
  'L' -> Just AboveAndRight
  'J' -> Just AboveAndLeft
  _ -> Nothing

readTraceBox :: IO [[Trace]]
readTraceBox = do
  parsed <- traverse (traverse parseTraces) . lines <$> readFile "src/assets/day-five-input.txt"
  maybe (fail "unexpected characters in input") pure parsed

type Position = (Int, Int)

type TraceBoxMap = Map.Map Position Trace

traceBoxMap :: [[Trace]] -> TraceBoxMap
traceBoxMap traceBox =
  Map.fromList
    [ ((r, c), trace')
    | (r, cols) <- zip [0 ..] traceBox,
      (c, trace') <- zip [0 ..] cols
    ]

type Direction = (Int, Int)

left :: Direction
left = (0, -1)

right :: Direction
right = (0, 1)

below :: Direction
below = (1, 0)

above :: Direction
above = (-1, 0)

allDirections :: [Direction]
allDirections = [left, right, above, below]

travelTraceBox :: [Direction] -> Position -> TraceBoxMap -> Maybe Trace
travelTraceBox directions pos boxMap =
    let key = foldr (\(rowMove, colMove) currentPos -> Data.Bifunctor.bimap (rowMove +) (colMove +) currentPos) pos directions
    in Map.lookup key boxMap

hasObstructiveNeighbor :: Position -> TraceBoxMap -> Bool
hasObstructiveNeighbor position traceMap =
    let neighbors = map (\direction -> travelTraceBox [direction] position traceMap) allDirections
    in elem (Just Obstruction) neighbors
