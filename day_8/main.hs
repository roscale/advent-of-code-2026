main = do
  let seed = "fstqncjw"
  let start = 1630
  let passLength = 16
  let longStart = 100000000000000 + start

  print $ map (findLetter seed) [start - 1 .. start - 1 + passLength - 1]
  print $ map (findLetter seed) [longStart - 1 .. longStart - 1 + passLength - 1]

findLetter seed i = seed !! until (< length seed) (findIndex (length seed)) i

findIndex seedLength i = (step - 1) + (step - 1) - delta
  where
    step = findStep seedLength i
    delta = i - findStepStart seedLength i

findStep seedLength i = length $ takeWhile (\s -> i >= seedLength + s) $ scanl (+) 0 [1 ..]

findStepStart seedLength i = seedLength + sum [0 .. (findStep seedLength i - 1)]
