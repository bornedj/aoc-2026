module DayFive where

import Data.Map.Strict qualified as Map
import qualified Data.Bifunctor
import Data.List (nub)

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
  Obstruction -> 0
  Damaged -> 0
    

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

data Corner = TopLeft | TopRight | BottomLeft | BottomRight deriving (Show)

type CornerPos = (Position, Corner)

findCorners :: TraceBoxMap -> [CornerPos]
findCorners tbMap =
    let (maxHeight, maxWidth) = fst (Map.findMax tbMap)
    in [((0,0), TopLeft), ((0,maxWidth), TopRight), ((maxHeight,0), BottomLeft), ((maxHeight, maxWidth), BottomRight)]

mapCorners :: [CornerPos] -> TraceBoxMap -> TraceBoxMap
mapCorners corners tbMap
    | length (nub (map fst corners)) /= 4 = error "trace box is one dimensional"
    | otherwise = foldr (\(pos, corner) acc -> Map.insert pos (toTraceType corner)  acc) tbMap corners
        where
            toTraceType corner = case corner of
                TopRight -> BelowAndLeft
                TopLeft -> BelowAndRight
                BottomRight -> AboveAndLeft
                BottomLeft -> AboveAndRight

travelTraceBox :: [Direction] -> Position -> TraceBoxMap -> Maybe Trace
travelTraceBox directions pos boxMap =
    let key = foldr (\(rowMove, colMove) currentPos -> Data.Bifunctor.bimap (rowMove +) (colMove +) currentPos) pos directions
    in Map.lookup key boxMap

hasObstructiveNeighbor :: Position -> TraceBoxMap -> Bool
hasObstructiveNeighbor position traceMap =
    let neighbors = map (\direction -> travelTraceBox [direction] position traceMap) allDirections
    in elem (Just Obstruction) neighbors

repl :: IO TraceBoxMap
repl = do
   tbm <- traceBoxMap <$> readTraceBox 
   let corners = findCorners tbm
   pure $ mapCorners corners tbm

-- - Each cell holds a set of candidates. A known trace has one candidate, and a damaged cell starts with all six shapes. Map Position [Shape] or Map Position (Set Shape) both work.
-- - Keep obstructions out of the candidate map. That way "neighbor not in the map" means "obstruction or off the grid", and both are handled the same way: they never connect. This changes Trace: Obstruction and Damaged describe tiles in the input, not shapes a cell can be. Consider a Shape type with only the six traces, used for candidates. Damaged then only exists while parsing.
-- - connections :: Shape -> [Direction] is where this design pays off. Each candidate check is just a membership test.
-- - opposite :: Direction -> Direction. With your offset tuples it's negating both parts. A Direction type with four constructors would read better and lets you write [minBound .. maxBound] for all four directions.
-- - The result: a cell with exactly one remaining candidate is solved. Anything with more stays damaged, which is why most of the interior of solvedTraceBox stays ..
