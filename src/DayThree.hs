module DayThree where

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

solve :: [[ForestCell]] -> Int
solve forest =
  length
    [ ()
    | (row, col) <- treePositions,
      k <- [1 .. maxSide row col],
      all (`elem` treePositions) [(row, col + k), (row + k, col), (row + k, col + k)]
    ]
  where
    height = length forest
    width = length $ head forest
    maxSide r c = min (width - 1 - c) (height - 1 - r)
    treePositions =
      [ (row, column)
      | (row, cells) <- zip [0 ..] forest,
        (column, Tree) <- zip [0 ..] cells
      ]

countTreeSquares :: IO Int
countTreeSquares = solve <$> readForest
