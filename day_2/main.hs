main = do
  input <- readFile "input.txt"
  print $ foldl advance 0 input

advance pos letter = pos + (step letter - pos) `mod` 6 + 1
  where
    step letter = case letter of
      'o' -> 0
      'y' -> 1
      'g' -> 2
      'b' -> 3
      'v' -> 4
      'r' -> 5
