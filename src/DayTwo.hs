module DayTwo where

import Data.List (mapAccumL, elemIndex)
import Data.Maybe (fromJust)

-- input with trailing whitespace stripped
input :: IO String
input = reverse . dropWhile (== '\n') . reverse <$> readFile "src/assets/day-two-input.txt"

pattern :: String
pattern = "roygbv"

waypointPattern :: String
waypointPattern = cycle pattern

solve :: String -> Int
solve = sum . snd . mapAccumL travel (drop 1 waypointPattern)
  where
    travel stream target =
      let (skipped, rest) = break (== target) stream
       in (drop 1 rest, length skipped + 1)

computeTravelDistance :: IO Int
computeTravelDistance = solve <$> input

-- solving with arithmetic in place of cycle solution
travel' :: String -> Int
travel' input = sum $ zipWith distance positions (drop 1 positions)
    where
        positions = 0 : map (fromJust . (`elemIndex` pattern)) input
        distance from to = (to - from - 1) `mod` length pattern + 1

computeTravelDistance' :: IO Int
computeTravelDistance' = travel' <$> input
