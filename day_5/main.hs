import Data.Char (digitToInt)
import Numeric (showOct)
import Data.Set (empty, insert)

main = do
  buttons <- words <$> readFile "input.txt"

  let functions = id : map (function . dropBrackets) buttons
  let combinations = [f3 . f2 . f1 | f1 <- functions, f2 <- functions, f3 <- functions]

  print $ sum $ foldl (\set f -> insert (f 0) set) empty combinations

dropBrackets = init . (drop 1)

function :: String -> (Int -> Int)
function s = case s of
  "oct" -> \n -> read $ showOct n ""
  "bksp" -> (`div` 10)
  ['*', t] -> (* digitToInt t)
  ['/', t] -> (`div` digitToInt t)
  [a, '-', '>', b] -> read . map (\c -> if c == a then b else c) . show
  t -> \n -> n * 10 + read t
