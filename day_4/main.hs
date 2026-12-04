import Control.Monad (foldM)
import Data.IntMap (empty, findWithDefault, insert)
import Data.List (find)
import Data.Maybe (fromJust, isJust)

main = do
  barcodes <- lines <$> readFile "input.txt"
  print $ sum $ map fewestInstructions barcodes
  print $ fewestInstructions $ concat barcodes

fewestInstructions barcode = fromJust $ find isValid [1 ..]
  where
    isValid len = isJust $ foldM assign empty colors
      where
        colors = filter (\c -> snd c /= '?') (zip [0 ..] barcode)

        assign map (index, color) = case findWithDefault '?' pos map of
          '?' -> Just (insert pos color map)
          c | c /= color -> Nothing
          _ -> Just map
          where
            pos = index `mod` len
