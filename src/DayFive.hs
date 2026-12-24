module DayFive where

import Data.Map.Strict qualified as Map

data Shape = Vertical | Horizontal | BelowAndRight | BelowAndLeft | AboveAndRight | AboveAndLeft deriving (Show, Eq, Enum, Bounded)

allShapes :: [Shape]
allShapes = [minBound .. maxBound]

data Trace = Obstruction | Damaged | Filled Shape deriving (Show, Eq)

type PrintTime = Int

basePrintTime :: Shape -> PrintTime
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
  '|' -> Just (Filled Vertical)
  '-' -> Just (Filled Horizontal)
  'F' -> Just (Filled BelowAndRight)
  '7' -> Just (Filled BelowAndLeft)
  'L' -> Just (Filled AboveAndRight)
  'J' -> Just (Filled AboveAndLeft)
  _ -> Nothing

readTraceBox :: IO [[Trace]]
readTraceBox = do
  parsed <- traverse (traverse parseTraces) . lines <$> readFile "src/assets/day-five-input.txt"
  maybe (fail "unexpected characters in input") pure parsed

type Position = (Int, Int)

type TraceBoxMap = Map.Map Position Trace

type CandidateMap = Map.Map Position [Shape]

candidateMap :: [[Trace]] -> CandidateMap
candidateMap traceBox = Map.fromList
    [ ((r, c), shape)
    | (r, cols) <- zip [0 ..] traceBox,
      (c, shape) <- zip [0 ..] (map traceToCandidateList cols),
      not (null shape)
    ]
    where
        traceToCandidateList t = case t of
            Filled Vertical -> [Vertical]
            Filled Horizontal -> [Horizontal]
            Filled BelowAndRight -> [BelowAndRight]
            Filled BelowAndLeft -> [BelowAndLeft]
            Filled AboveAndLeft -> [AboveAndLeft]
            Filled AboveAndRight -> [AboveAndRight]
            Damaged -> allShapes
            Obstruction -> []

traceBoxMap :: [[Trace]] -> TraceBoxMap
traceBoxMap traceBox =
  Map.fromList
    [ ((r, c), trace')
    | (r, cols) <- zip [0 ..] traceBox,
      (c, trace') <- zip [0 ..] cols
    ]

-- Left' and Right' to not conflict with Prelude Left and Right
data Direction = Left' | Right' | Down | Up  deriving (Show, Bounded, Enum)

allDirections :: [Direction]
allDirections = [minBound .. maxBound]

connections :: Shape -> [Direction]
connections s = case s of
    Vertical -> [Down, Up]
    Horizontal -> [Left', Right']
    BelowAndRight -> [Down, Right']
    BelowAndLeft -> [Down, Left']
    AboveAndLeft -> [Up, Left']
    AboveAndRight -> [Up, Right']

deduceTraceType :: Position -> CandidateMap -> Trace
deduceTraceType = undefined

repl :: IO CandidateMap
repl = candidateMap <$> readTraceBox

-- - Each cell holds a set of candidates. A known trace has one candidate, and a damaged cell starts with all six shapes. Map Position [Shape] or Map Position (Set Shape) both work.
-- - Keep obstructions out of the candidate map. That way "neighbor not in the map" means "obstruction or off the grid", and both are handled the same way: they never connect. This changes Trace: Obstruction and Damaged describe tiles in the input, not shapes a cell can be. Consider a Shape type with only the six traces, used for candidates. Damaged then only exists while parsing.
-- - connections :: Shape -> [Direction] is where this design pays off. Each candidate check is just a membership test.
-- - opposite :: Direction -> Direction. With your offset tuples it's negating both parts. A Direction type with four constructors would read better and lets you write [minBound .. maxBound] for all four directions.
-- - The result: a cell with exactly one remaining candidate is solved. Anything with more stays damaged, which is why most of the interior of solvedTraceBox stays ..
