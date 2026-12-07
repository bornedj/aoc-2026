module DayTwo (computeTravelDistance, computeTravelDistance', computeMaxTravelDistance) where 

import Data.List (mapAccumL, sortOn)
import Data.Char (isSpace)

data Color = R | O | Y | G | B | V deriving (Eq, Show, Enum, Bounded, Ord)

parseColor :: Char -> Maybe Color
parseColor c = case c of
  'r' -> Just R
  'o' -> Just O
  'y' -> Just Y
  'g' -> Just G
  'b' -> Just B
  'v' -> Just V
  _ -> Nothing

readColors :: IO [Color]
readColors = do
  whiteSpacelessInput <- filter (not . isSpace) <$> readFile "src/assets/day-two-input.txt"
  maybe (fail "unexpected characters in input") pure (traverse parseColor whiteSpacelessInput)

pattern :: [Color]
pattern = [minBound .. maxBound]

patternLength :: Int
patternLength = length pattern

waypointPattern :: [Color]
waypointPattern = cycle pattern

solve :: [Color] -> Int
solve = sum . snd . mapAccumL travelDistance (drop 1 waypointPattern)
  where
    travelDistance stream target =
      let (skipped, rest) = break (== target) stream
       in (drop 1 rest, length skipped + 1)

computeTravelDistance :: IO Int
computeTravelDistance = solve <$> readColors

-- solving with arithmetic in place of cycle solution
travel :: [Color] -> Int
travel input = sum $ zipWith distance positions (drop 1 positions)
  where
    positions = fromEnum R : map fromEnum input
    distance from to = (to - from - 1) `mod` patternLength + 1

computeTravelDistance' :: IO Int
computeTravelDistance' = travel <$> readColors

-- part two
distanceBehind :: Color -> Color -> Int
distanceBehind startC indexC =
    let start = fromEnum startC
        index = fromEnum indexC
    in (start - index) `mod` patternLength

computeMaxTravelDistance :: IO Int
computeMaxTravelDistance = travel . sortOn (distanceBehind R) <$> readColors
