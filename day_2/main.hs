import Data.List (elemIndex, sortBy)
import Data.Maybe (fromJust)
import Data.Ord (comparing)

main = do
  input <- readFile "input.txt"
  let waypoints = map waypoint input

  print $ foldl next 0 waypoints

waypoint letter = case letter of
  'r' -> 0
  'o' -> 1
  'y' -> 2
  'g' -> 3
  'b' -> 4
  'v' -> 5

next from to = from + step from to

step from to = (to - from - 1) `mod` 6 + 1
