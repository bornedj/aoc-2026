module DayFour where

import Data.List (find, nub, unfoldr, transpose)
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

-- group by positions consider R?GR?GRRG, with a group size of three
-- R?GR?GRRG
-- 012012012
-- all positions are equivalent
chunksOf :: Int -> [a] -> [[a]]
chunksOf chunkSize = unfoldr (\chunk -> if null chunk then Nothing else Just (splitAt chunkSize chunk))

-- Groupings are done through chunking.
-- Transposing aligns the positions.
-- A chunk size is valid when the position list
-- contains exactly one color, or one Color and the wildcard
isValidChunkSize :: [[Color]] -> Bool
isValidChunkSize = all (predicate . nub) . transpose
    where
        predicate distinctPosColors = case length distinctPosColors of
            1 -> True
            2 -> Wildcard `elem` distinctPosColors
            _ -> False

shortestCodeChunk :: Barcode -> [[Color]]
shortestCodeChunk code = fromMaybe [] $ find isValidChunkSize $ map (`chunksOf` code) [1..(length code)]

validChunksToInstruction :: [[Color]] -> Instructions
validChunksToInstruction = map pickColor . transpose
    where
        pickColor = fromMaybe R . find (/= Wildcard)

findShortestInstruction :: Barcode -> Instructions
findShortestInstruction = validChunksToInstruction . shortestCodeChunk

solve :: [Barcode] -> Int
solve = sum . map (length . findShortestInstruction)

computeTotalInstructions :: IO Int
computeTotalInstructions = solve <$> readBarcodes

-- part two
-- instead of line separated bar codes,
-- its all one long barcode
readLongBarcode :: IO Barcode
readLongBarcode = do
  parsed <- traverse parseColor . filter (/= '\n') <$> readFile "src/assets/day-four-input.txt"
  maybe (fail "unexpected characters in input") pure parsed

solve' :: Barcode -> Int
solve' = length . findShortestInstruction

computeLongInstruction :: IO Int
computeLongInstruction = solve' <$> readLongBarcode
