module DayTwo where

import Data.List (mapAccumL)

-- input with trailing whitespace stripped
input :: IO String
input = reverse . dropWhile (== '\n') . reverse <$> readFile "src/assets/day-two-input.txt"

waypointPattern :: String
waypointPattern = cycle "roygbv"

solve :: String -> Int
solve = sum . snd . mapAccumL travel (drop 1 waypointPattern)
  where
    travel stream target =
      let (skipped, rest) = break (== target) stream
       in (drop 1 rest, length skipped + 1)

computeTravelDistance :: IO Int
computeTravelDistance = solve <$> input
