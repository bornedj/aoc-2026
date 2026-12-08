module DayThree (countRotatedTreeSquares, countTreeSquares) where

import Data.Set qualified as S

data ForestCell = Tree | Ground deriving (Show)

parseForestCell :: Char -> Maybe ForestCell
parseForestCell c = case c of
  '#' -> Just Tree
  '.' -> Just Ground
  _ -> Nothing

readForest :: IO [[ForestCell]]
readForest = do
  rawInput <- readFile "src/assets/day-three-input.txt"
  maybe (fail "unexpected characters in input") pure $ traverse (traverse parseForestCell) $ lines rawInput

type Position = (Int, Int)

treePositions :: [[ForestCell]] -> S.Set Position
treePositions forest =
  S.fromList
    [ (row, column)
    | (row, cells) <- zip [0 ..] forest,
      (column, Tree) <- zip [0 ..] cells
    ]

type Offset = (Int, Int)

rotateClockwise :: Offset -> Offset
rotateClockwise (deltaRow, deltaCol) = (deltaCol, -deltaRow)

computeOffset :: Position -> Position -> Offset
computeOffset (row, col) (row', col') = (row' - row, col' - col)

offsetBy :: Position -> Offset -> Position
offsetBy (startR, startC) (distanceR, distanceC) = (startR + distanceR, startC + distanceC)

countSquaresBy :: (Offset -> Bool) -> S.Set Position -> Int
countSquaresBy isAllowedEdge positions =
  length
    [ ()
    | tree <- S.toList positions,
      tree' <- S.toList (snd (S.split tree positions)),
      let edge = computeOffset tree tree',
      isAllowedEdge edge,
      let side = rotateClockwise edge,
      S.member (offsetBy tree side) positions,
      S.member (offsetBy tree' side) positions
    ]

countTreeSquares :: IO Int
countTreeSquares = countSquaresBy isLevel . treePositions <$> readForest
    where
        -- the dc > 0 is redundant here, since the split in the comprehension guarentees that the 
        -- tree' is one to the right of it in the matrix
        isLevel (dr, dc) = dr == 0 && dc > 0

countRotatedTreeSquares :: IO Int
countRotatedTreeSquares = countSquaresBy pointsRight . treePositions <$> readForest
    where
        pointsRight (_, dc) = dc > 0
