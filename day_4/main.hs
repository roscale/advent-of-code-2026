import Data.IntMap (empty, insert, lookup)
import Data.List (find)
import Data.Maybe (fromJust, isJust)
import Prelude hiding (lookup)

main = do
  barcodes <- lines <$> readFile "input.txt"
  print $ sum $ map fewestInstructions barcodes
  print $ fewestInstructions $ concat barcodes

fewestInstructions barcode = fromJust $ find isValid [1 ..]
  where
    isValid len = isJust $ foldl' assign (Just empty) (filter (\p -> snd p /= '?') (zip [0 ..] barcode))
      where
        assign map (index, color) = case map of
          Nothing -> Nothing
          Just map -> case lookup pos map of
            Nothing -> Just (insert pos color map)
            Just '?' -> Just (insert pos color map)
            Just c | c /= color -> Nothing
            _ -> Just map
            where
              pos = index `mod` len
