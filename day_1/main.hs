import Data.IntMap (empty, insertWith, toList)
import Data.IntMap qualified
import Data.List
import Data.Ord

main = do
  input <- readFile "input.txt"

  let ids :: [Int] = map read $ lines input

  let freqs = frequencies ids
  let mostCommon = map fst $ sortOn (Down . snd) $ toList freqs
  let leastCommon = reverse mostCommon

  print $ product $ take 3 mostCommon
  print $ product $ take 3 leastCommon

frequencies = foldr increment empty
  where
    increment id = insertWith (+) id 1
