import Data.Array (Ix (range))
import Data.List ((!?))
import Data.Maybe (fromJust, isJust)

main = do
  matrix <- lines <$> readFile "input.txt"
  let len = length matrix

  print $ sum $ map (squaresAt matrix) $ grid len

squaresAt matrix (x, y) = case isTree (x, y) of
  False -> 0
  True -> length squares
  where
    squares =
      filter (all isTree) $ map getBottomCorners rightTrees

    rightTrees = filter isTree area
      where
        area = [(dx, dy) | dx <- [x + 1 .. limit], dy <- [y .. limit]]
        limit = length matrix - 1

    getBottomCorners right = [bottom, bottomRight]
      where
        (dx, dy) = dist (x, y) right
        bottom = (x - dy, y + dx)
        bottomRight = (x + dx - dy, y + dy + dx)

    isTree p = at p == Just '#'
    at (x, y) = matrix !? y >>= (!? x)

countTrues = length . filter id

grid len = [(x, y) | x <- [0 .. len - 1], y <- [0 .. len - 1]]

dist (xa, ya) (xb, yb) = (xb - xa, yb - ya)
