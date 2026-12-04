module DayOne where
import qualified Data.IntMap.Strict as IntMap
import Data.List (sortOn)
import Data.Ord (Down(..))

input :: IO String
input = readFile "src/assets/day-one-input.txt"

solve :: String -> Int
solve = product 
    . take 3
    . map fst
    . sortOn (Down . snd)
    . IntMap.toList
    . IntMap.fromListWith (+)
    . map ((,1 :: Int) . read)
    . lines

multiplyThreeMostCommonCodes :: IO Int
multiplyThreeMostCommonCodes = solve <$> input
