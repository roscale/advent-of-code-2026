import Data.Array (Ix (range))
import Data.List ((!?))
import Data.Maybe (fromJust, isJust)

main = do
  matrix <- lines <$> readFile "input.txt"

  print $ sum $ squares matrix False
  print $ sum $ squares matrix True

squares matrix withRotations = map (squaresAt matrix withRotations) grid
  where
    grid = [(x, y) | x <- [0 .. len - 1], y <- [0 .. len - 1]]
    len = length matrix
  
squaresAt matrix withRotations (x, y) = case isTree (x, y) of
  False -> 0
  True -> length squares
  where
    squares = filter (all isTree) $ map getBottomCorners rightTrees

    rightTrees = filter isTree area
      where
        area = [(dx, dy) | dx <- [x + 1 .. edge], dy <- ys]
        ys = if withRotations then [y .. edge] else [y]
        edge = length matrix - 1

    getBottomCorners (rightX, rightY) = [bottom, bottomRight]
      where
        (dx, dy) = (rightX - x, rightY - y)
        bottom = (x - dy, y + dx)
        bottomRight = (x + dx - dy, y + dy + dx)

    isTree p = at p == Just '#'
    at (x, y) = matrix !? y >>= (!? x)
