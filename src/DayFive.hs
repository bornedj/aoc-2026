module DayFive where

import Data.Map.Strict qualified as Map

data Shape = Vertical | Horizontal | BelowAndRight | BelowAndLeft | AboveAndRight | AboveAndLeft deriving (Show, Eq, Enum, Bounded)

-- represents a cell whose value is undetermined
allShapes :: [Shape]
allShapes = [minBound .. maxBound]

type PrintTime = Int

basePrintTime :: Shape -> PrintTime
basePrintTime t = case t of
  Vertical -> 2
  Horizontal -> 3
  BelowAndRight -> 5
  BelowAndLeft -> 7
  AboveAndRight -> 11
  AboveAndLeft -> 13

parseCandidate :: Char -> [Shape]
parseCandidate c = case c of
  '#' -> []
  '.' -> allShapes
  '|' -> [Vertical]
  '-' -> [Horizontal]
  'F' -> [BelowAndRight]
  '7' -> [BelowAndLeft]
  'L' -> [AboveAndRight]
  'J' -> [AboveAndLeft]
  _ -> error "Unexpected char in problem input"


readCandidateMap :: IO CandidateMap
readCandidateMap = do
    parsed <- map (map parseCandidate) . lines <$> readFile "src/assets/day-five-input.txt"
    pure $ Map.fromList [ ((r,c), shape) | (r, cols) <- zip [0..] parsed, (c, shape) <- zip [0..] cols, not (null shape) ]

type Position = (Int, Int)

type CandidateMap = Map.Map Position [Shape]

-- Left' and Right' to not conflict with Prelude Left and Right
data Direction = Left' | Right' | Down | Up  deriving (Show, Bounded, Enum)

opposite :: Direction -> Direction
opposite d = case d of 
    Left' -> Right'
    Right' -> Left'
    Down -> Up
    Up -> Down

offsetBy :: Direction -> Position -> Position
offsetBy direction (r, c) = case direction of
    Left' -> (r, c - 1)
    Right' -> (r, c + 1)
    Up -> (r - 1, c)
    Down -> (r + 1, c)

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

deduceTraceType :: Position -> CandidateMap -> [Shape]
deduceTraceType pos cMap = undefined

getNeighbors :: Position -> CandidateMap -> [(Direction, [Shape])]
getNeighbors pos cMap =
    let lookups = map (\direction -> (direction, Map.findWithDefault [] (offsetBy direction pos) cMap)) allDirections
    in [neighbor | neighbor <- lookups, not (null (snd neighbor))]

-- - Each cell holds a set of candidates. A known trace has one candidate, and a damaged cell starts with all six shapes. Map Position [Shape] or Map Position (Set Shape) both work.
-- - Keep obstructions out of the candidate map. That way "neighbor not in the map" means "obstruction or off the grid", and both are handled the same way: they never connect. This changes Trace: Obstruction and Damaged describe tiles in the input, not shapes a cell can be. Consider a Shape type with only the six traces, used for candidates. Damaged then only exists while parsing.
-- - connections :: Shape -> [Direction] is where this design pays off. Each candidate check is just a membership test.
-- - opposite :: Direction -> Direction. With your offset tuples it's negating both parts. A Direction type with four constructors would read better and lets you write [minBound .. maxBound] for all four directions.
-- - The result: a cell with exactly one remaining candidate is solved. Anything with more stays damaged, which is why most of the interior of solvedTraceBox stays ..
