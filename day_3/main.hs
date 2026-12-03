import Data.Array (Ix (range))
import Data.List ((!?))
import Data.Maybe (fromJust, isJust)

main = do
  matrix <- lines <$> readFile "input.txt"
  let len = length matrix

  print $ sum $ map (squaresAt matrix) $ grid len

squaresAt matrix (y, x) = case isTree (y, x) of
  False -> 0
  True -> countSquares
  where
    countSquares = countTrues $ map isSquare (possibleSquares)

    possibleSquares = [possibleSquare d | d <- takeWhile withinBounds [1 ..]]
    possibleSquare d = [(y, x), (y, x + d), (y + d, x), (y + d, x + d)]

    isSquare = all isTree
    isTree p = at p == '#'

    withinBounds d = isJust $ maybeAt (y + d, x + d)
    at p = fromJust $ maybeAt p
    maybeAt (y, x) = matrix !? y >>= (!? x)

countTrues = length . filter id

grid len = [(y, x) | y <- [0 .. len - 1], x <- [0 .. len - 1]]
