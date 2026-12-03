import Data.List ((!?))

main = do
  matrix <- lines <$> readFile "input.txt"

  print $ sum $ squares matrix False
  print $ sum $ squares matrix True

squares matrix withRotations = map squaresAt grid
  where
    len = length matrix
    grid = [(x, y) | x <- [0 .. len - 1], y <- [0 .. len - 1]]

    squaresAt (x, y) = case isTree (x, y) of
      False -> 0
      True -> length squares
      where
        squares = filter (all isTree) $ map bottomCorners rightTrees

        rightTrees = filter isTree area
          where
            area = [(dx, dy) | dx <- [x + 1 .. len - 1], dy <- ys]
            ys = if withRotations then [y .. len - 1] else [y]

        bottomCorners (rightX, rightY) = [bottomLeft, bottomRight]
          where
            (dx, dy) = (rightX - x, rightY - y)
            bottomLeft = (x - dy, y + dx)
            bottomRight = (x + dx - dy, y + dy + dx)

        isTree p = at p == Just '#'
        at (x, y) = matrix !? y >>= (!? x)
