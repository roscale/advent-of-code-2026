import Data.Array (Ix (range))
import Data.List ((!?))
import Data.Maybe (fromJust, isJust)

main = do
  matrix <- lines <$> readFile "input.txt"
  let len = length matrix

  print $ sum $ map (squaresAt matrix) $ grid len

squaresAt matrix (y, x) = case isTree (y, x) of
  False -> 0
  True -> length squares
  where
    squares = filter isSquare potentialSquares

    potentialSquares = takeWhile (all withinBounds) $ map potentialSquare [1 ..]
    potentialSquare d = [(y, x), (y, x + d), (y + d, x), (y + d, x + d)]

    isSquare = all isTree
    isTree p = at p == '#'

    withinBounds p = isJust $ maybeAt p
    at p = fromJust $ maybeAt p
    maybeAt (y, x) = matrix !? y >>= (!? x)

countTrues = length . filter id

grid len = [(y, x) | y <- [0 .. len - 1], x <- [0 .. len - 1]]
