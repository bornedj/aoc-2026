module DayFive where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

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
parseCandidateMap s =
  let parsed = map (map parseCandidate) $ lines s
   in Map.fromList [((r, c), shape) | (r, cols) <- zip [0 ..] parsed, (c, shape) <- zip [0 ..] cols, not (null shape)]

readCandidateMap :: IO CandidateMap
readCandidateMap = parseCandidateMap <$> readFile "src/assets/day-five-input.txt"

type Position = (Int, Int)

type CandidateMap = Map.Map Position [Shape]

-- Left' and Right' to not conflict with Prelude Left and Right
data Direction = Left' | Right' | Down | Up deriving (Show, Bounded, Enum, Eq, Ord)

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

type Rule = CandidateMap -> Position -> Shape -> Bool

connectsMutually :: Rule
connectsMutually cMap pos shape =
  let neighborCandidates = [(d, candidates) | d <- allDirections, let candidates = Map.findWithDefault [] (offsetBy d pos) cMap]
   in all (uncurry directionAllows) neighborCandidates
  where
    canConnect :: Direction -> Shape -> Bool
    canConnect d s = d `elem` connections s
    directionAllows :: Direction -> [Shape] -> Bool
    directionAllows d nc =
      if canConnect d shape
        then any (elem (opposite d) . connections) nc
        else null nc || any (notElem (opposite d) . connections) nc

deduceMapWith :: [Rule] -> CandidateMap -> CandidateMap
deduceMapWith [] _ = error "must pass rules for candidate mapping"
deduceMapWith rules cMap =
    let mapped = Map.mapWithKey deduce cMap
    in if mapped == cMap then mapped else deduceMapWith rules mapped
    where
        deduce pos = filter (\shape -> all (\rule -> rule cMap pos shape) rules)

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
  let filteredMap = Map.map head . Map.filter ((== 1) . length) $ deduceMapWith [connectsMutually] cMap
   in sum . Map.elems $ Map.mapWithKey computePrintTime filteredMap

partOne :: IO Int
partOne = solve <$> readCandidateMap

type ChainId = Position

type ChainMap = Map.Map Position ChainId

type Chain = Set.Set Position

determineChains :: CandidateMap -> ChainMap
determineChains candidates =
  let identifiedTraceKeys = Map.keys $ Map.filter ((== 1) . length) candidates
   in foldr createChainMap Map.empty identifiedTraceKeys
  where
    insertChain pos chainMap = Map.union chainMap $ Map.fromSet (const pos) $ followChain pos Set.empty candidates
    createChainMap :: Position -> ChainMap -> ChainMap
    createChainMap pos chainMap
      | Map.member pos chainMap = chainMap
      | otherwise = insertChain pos chainMap

followChain :: Position -> Chain -> CandidateMap -> Chain
followChain pos chain cMap = case Map.lookup pos cMap of
  Just [shape]
    | pos `Set.notMember` chain ->
        foldl' (\chain' direction -> followChain (offsetBy direction pos) chain' cMap) (pos `Set.insert` chain) (connections shape)
  _ -> chain

partTwo :: IO Int
partTwo = undefined

-- Part two: every trace must form one circuit through all non-obstruction
-- cells (a Hamiltonian cycle). Part one's mutual-connection rule is purely
-- local, so it can't rule out small closed loops; that needs these steps:
--
-- 1. Track chains: determined connections link cells into chains, each with
--    two loose ends (union-find, or a Map from position to chain id).
-- 2. Add a no-early-loop rule to deduceTraceType: a shape that connects to the
--    other end of its own chain is invalid unless that chain already contains
--    every cell. Run it in the same until-nothing-changes loop as part one.
-- 3. If deduction stalls with cells still undetermined, search: pick the cell
--    with the fewest candidates, assume each one, rerun deduction, and drop
--    the branch if any cell has no candidates left or a loop closed early.
--    Return solutions as a lazy list so taking the first one stops the search.
-- 4. Verify: following connections from any cell returns to it after exactly
--    as many steps as there are non-obstruction cells.
