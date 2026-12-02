import Data.List
import Data.Ord

main = do
  input <- readFile "input.txt"
  let waypoints = map waypoint input

  print $ foldl next 0 waypoints

  let longest = sortOn (Down . distance 0) waypoints
  print $ foldl next 0 longest

waypoint letter = case letter of
  'r' -> 0
  'o' -> 1
  'y' -> 2
  'g' -> 3
  'b' -> 4
  'v' -> 5

next from to = from + distance from to

distance from to = (to - from - 1) `mod` 6 + 1
