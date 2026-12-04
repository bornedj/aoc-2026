module DayOne where

import Data.IntMap.Strict qualified as IntMap
import Data.List (sortBy)
import Data.Ord (Down (..), comparing)

input :: IO String
input = readFile "src/assets/day-one-input.txt"

solve :: ((Int, Int) -> (Int, Int) -> Ordering) -> String -> Int
solve comparison =
  product
    . take 3
    . map fst
    . sortBy comparison
    . IntMap.toList
    . IntMap.fromListWith (+)
    . map ((,1 :: Int) . read)
    . lines

multiplyThreeMostCommonCodes :: IO Int
multiplyThreeMostCommonCodes = solve (comparing (Down . snd)) <$> input

multiplyThreeLeastCommonCodes :: IO Int
multiplyThreeLeastCommonCodes = solve (comparing snd) <$> input
