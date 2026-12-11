module DayFour where
import Data.List (group)

data Color = R | O | Y | G | B | V | Wildcard deriving (Show, Eq)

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

isValidInstruction :: Barcode -> Instructions -> Bool
isValidInstruction barcode instructions =
    let codeLength = length barcode
        repeatedInstruction = take codeLength $ cycle instructions
    in all (\(instruction, code) -> code == Wildcard || instruction == code) (zip repeatedInstruction barcode)

splitBarcode :: Barcode -> [(Color, Int)] 
splitBarcode barcode = map countGroupLength $ group barcode
    where
        countGroupLength colorGroup@(color:_) = (color, length colorGroup)
        countGroupLength [] = error "should be no empty inputs in read file"

findShortestInstruction :: Barcode -> Instructions
findShortestInstruction barcode = undefined

computeInstructionCount :: IO Int
computeInstructionCount = undefined
