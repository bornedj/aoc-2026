module DayFive where

import Data.Map.Strict qualified as Map

data Shape = Vertical | Horizontal | BelowAndRight | BelowAndLeft | AboveAndRight | AboveAndLeft deriving (Show, Eq, Enum, Bounded)

-- represents a cell whose value is undetermined
allShapes :: [Shape]
allShapes = [minBound .. maxBound]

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

parseCandidateMap :: String -> CandidateMap
parseCandidateMap s = let parsed = map (map parseCandidate) $ lines s
    in Map.fromList [ ((r,c), shape) | (r, cols) <- zip [0..] parsed, (c, shape) <- zip [0..] cols, not (null shape) ]

readCandidateMap :: IO CandidateMap
readCandidateMap = parseCandidateMap <$> readFile "src/assets/day-five-input.txt"

type Position = (Int, Int)

type CandidateMap = Map.Map Position [Shape]

-- Left' and Right' to not conflict with Prelude Left and Right
data Direction = Left' | Right' | Down | Up  deriving (Show, Bounded, Enum, Eq, Ord)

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

deduceTraceType :: Position -> CandidateMap -> [Shape] -> [Shape]
deduceTraceType pos cMap = filter (\shape -> all (directionAllows shape) allDirections)
    where
        canConnect :: Direction -> Shape -> Bool
        canConnect d s = d `elem` connections s
        directionAllows :: Shape -> Direction -> Bool
        directionAllows s d =
            let neighborCandidates = Map.findWithDefault [] (offsetBy d pos) cMap
            in if canConnect d s then any (elem (opposite d) . connections) neighborCandidates
               else null neighborCandidates || any (notElem (opposite d) . connections) neighborCandidates

deduceMap :: CandidateMap -> CandidateMap
deduceMap cMap =
    let mapped = Map.mapWithKey deduce cMap
    in if mapped == cMap then mapped else deduceMap mapped
    where
        deduce pos = deduceTraceType pos cMap

type PrintTime = Int

basePrintTime :: Shape -> PrintTime
basePrintTime t = case t of
  Vertical -> 2
  Horizontal -> 3
  BelowAndRight -> 5
  BelowAndLeft -> 7
  AboveAndRight -> 11
  AboveAndLeft -> 13

computePrintTime :: Position -> Shape -> Int
computePrintTime (row, col) shape = (1 + row + (col * 1000)) * basePrintTime shape

solve :: CandidateMap -> Int
solve cMap =
    let filteredMap = Map.map head . Map.filter ((==1) . length) $ deduceMap cMap
    in sum . Map.elems $ Map.mapWithKey computePrintTime filteredMap

partOne :: IO Int
partOne = solve <$> readCandidateMap
