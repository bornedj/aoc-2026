module DayFour where

import Data.List (find)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Maybe (fromMaybe)

data Color = R | O | Y | G | B | V | Wildcard deriving (Show, Eq, Ord)

type Barcode = [Color]

type Instructions = [Color]

parseColor :: Char -> Maybe Color
parseColor c = case c of
  'r' -> Just R
  'o' -> Just O
  'y' -> Just Y
  'g' -> Just G
  'b' -> Just B
  'v' -> Just V
  '?' -> Just Wildcard
  _ -> Nothing

readBarcodes :: IO [Barcode]
readBarcodes = do
  parsed <- traverse (traverse parseColor) . lines <$> readFile "src/assets/day-four-input.txt"
  maybe (fail "unexpected characters in input") pure parsed

-- use modulo to group by positions
-- consider R?GR?GRRG, with a group size of three
-- R?GR?GRRG
-- 012012012
-- all positions are equivalent
modCodes :: Barcode -> Int -> [(Int, Color)]
modCodes code groupSize = zipWith (\color index -> (index `mod` groupSize, color)) code [0 ..]

codeMap :: [(Int, Color)] -> Map.Map Int [Color]
codeMap modcode = Map.fromListWith (++) [(k, [v]) | (k, v) <- modcode]

isValidMap :: Map.Map Int [Color] -> Bool
isValidMap m = all predicate $ Map.toList m
  where
    predicate (_, positions) = case length (Set.fromList positions) of
      0 -> error "a color must exist in the pattern"
      1 -> True
      2 -> Wildcard `elem` positions
      _ -> False

shortestCodeMap :: Barcode -> Maybe (Map.Map Int [Color])
shortestCodeMap barcode = find isValidMap $ map (codeMap . modCodes barcode) [1..(length barcode)]

codeMapToInstruction :: Map.Map Int [Color] -> Instructions
codeMapToInstruction = foldr (\(_, colors) acc -> fromMaybe R (find (/= Wildcard) colors):acc) [] . Map.toList

findShortestInstruction :: Barcode -> Maybe Instructions
findShortestInstruction = fmap codeMapToInstruction . shortestCodeMap

solve :: [Barcode] -> Maybe Int
solve codes = do
    shortestInstructions <- traverse findShortestInstruction codes
    let lengths = map length shortestInstructions
    pure $ sum lengths

computeTotalInstructions :: IO (Maybe Int)
computeTotalInstructions = solve <$> readBarcodes

-- repl stuff
exampleCode :: [Color]
exampleCode = [R, R, G] ++ concat (replicate 2 [R, Wildcard, G])

modExample :: [(Int, Color)]
modExample = modCodes exampleCode 3

exampleMap :: Map.Map Int [Color]
exampleMap = Map.fromListWith (++) [(k, [v]) | (k, v) <- modExample]
