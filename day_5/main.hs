import Data.Char (digitToInt)
import Data.Set (empty, insert, notMember)
import Numeric (showOct)

main = do
  buttons <- words <$> readFile "input.txt"

  let dropBrackets = init . (drop 1)
  let functions = map (function . dropBrackets) buttons

  let combinations = [f1 . f2 . f3 | f1 <- functions, f2 <- functions, f3 <- functions]
  print $ sum $ foldl (\set f -> insert (f 0) set) empty combinations

  let limit f n = let res = f n in if res > 9999 then n else res
  print $ sum $ explore (map limit functions) 0 empty

function :: String -> (Int -> Int)
function s = case s of
  "oct" -> \n -> read $ showOct n ""
  "bksp" -> (`div` 10)
  ['*', t] -> (* digitToInt t)
  ['/', t] -> (`div` digitToInt t)
  [a, '-', '>', b] -> read . map (\c -> if c == a then b else c) . show
  t -> \n -> n * 10 + read t

explore functions n visited = foldl' evaluate visited functions
  where
    evaluate visited f =
      if notMember result visited
        then
          explore functions result (insert result visited)
        else
          visited
      where
        result = f n
