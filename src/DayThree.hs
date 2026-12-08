module DayThree where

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

solve :: [[ForestCell]] -> Int
solve forest =
  let positions = treePositions forest
  in length
    [ ()
    | (row, col) <- S.toList positions,
      k <- [1 .. maxSide row col],
      all (`S.member` positions) [(row, col + k), (row + k, col), (row + k, col + k)]
    ]
  where
    height = length forest
    width = length $ head forest
    maxSide r c = min (width - 1 - c) (height - 1 - r)

countTreeSquares :: IO Int
countTreeSquares = solve <$> readForest
