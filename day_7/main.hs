import Data.Map qualified as Map

data Instruction
  = At {coords :: (Int, Int)}
  | From {delta :: (Int, Int), other :: String}
  | Between {a :: String, b :: String}
  deriving (Show)

main = do
  instructions <- Map.fromList <$> map parseInstruction <$> lines <$> readFile "input.txt"

  print $ resolve instructions "SHOVEL"

resolve instructions location = case instructions Map.! location of
  At coords -> coords
  From delta other -> add delta (resolve instructions other)
  Between a b -> between (resolve instructions a) (resolve instructions b)

parseInstruction line = case words line of
  [location, "is", "at", coords] -> (location, At (parseCoords coords))
  [location, "is", delta, "from", other] -> (location, From (parseCoords delta) other)
  [location, "is", "between", a, "and", b] -> (location, Between a b)

parseCoords = (both readSigned) . (splitOn1 ',')

splitOn1 delimiter string = (before, after)
  where
    before = fst split
    after = drop 1 (snd split)
    split = break (== delimiter) string

both f (a, b) = (f a, f b)

readSigned ('+' : rest) = read rest
readSigned rest = read rest

add (a, b) (c, d) = (a + c, b + d)

between (a, b) (c, d) = ((a + c) `div` 2, (b + d) `div` 2)
