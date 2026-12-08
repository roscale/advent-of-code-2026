import Data.Tree (Tree(subForest))
main = do
  let seed = "fstqncjw"
  let start = 1630
  let passLength = 16

  let (string, _) = until (\(string, _) -> length string >= start + passLength) append (seed, 1)

  print $ take passLength $ drop (start - 1) $ string

append (string, step) = (string ++ reverse suffix, step + 1)
  where
    suffix = take step $ drop (step - 1) $ string
