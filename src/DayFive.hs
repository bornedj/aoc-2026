module DayFive where

import Data.Map.Strict qualified as Map
import qualified Data.Bifunctor

type PrintTime = Int

data Trace = Obstruction | Damaged | Vertical PrintTime | Horizontal PrintTime | BelowAndRight PrintTime | BelowAndLeft PrintTime | AboveAndRight PrintTime | AboveAndLeft PrintTime
  deriving (Show, Eq)

parseTraces :: Char -> Maybe Trace
parseTraces c = case c of
  '#' -> Just Obstruction
  '.' -> Just Damaged
  '|' -> Just (Vertical 2)
  '-' -> Just (Horizontal 3)
  'F' -> Just (BelowAndRight 5)
  '7' -> Just (BelowAndLeft 7)
  'L' -> Just (AboveAndRight 11)
  'J' -> Just (AboveAndLeft 13)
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
