module DayFive where

data Traces = Obstruction | Damaged | Vertical | Horizontal | BelowAndRight | BelowAndLeft | AboveAndRight | AboveAndLeft 

parseTraces :: Char -> Maybe Traces
parseTraces c = case c of
    '#' -> Just Obstruction
    '.' -> Just Damaged
    '|' -> Just Vertical
    '-' -> Just Horizontal
    'F' -> Just BelowAndRight
    '7' -> Just BelowAndLeft
    'L' -> Just AboveAndRight
    'J' -> Just AboveAndLeft
    _ -> Nothing
