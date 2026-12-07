import Data.Map qualified as Map
import Data.SBV
import Data.Set qualified as Set

data Instruction
  = At {location :: String, coords :: (Int, Int)}
  | From {location :: String, delta :: (Int, Int), other :: String}
  | Between {location :: String, a :: String, b :: String}
  deriving (Show)

namesIn :: Instruction -> [String]
namesIn (At location _) = [location]
namesIn (From location _ other) = [location, other]
namesIn (Between location a b) = [location, a, b]

allNames = Set.toList . Set.fromList . concatMap namesIn

main = do
  instructions <- map parseInstruction <$> lines <$> readFile "input.txt"
  res <- sat (model instructions)
  print (getModelValue "SHOVEL_x" res :: Maybe AlgReal, getModelValue "SHOVEL_y" res :: Maybe AlgReal)
  print (getModelValue "X_x" res :: Maybe AlgReal, getModelValue "X_y" res :: Maybe AlgReal)

parseInstruction line = case words line of
  [location, "is", "at", coords] -> At location (parseCoords coords)
  [location, "is", delta, "from", other] -> From location (parseCoords delta) other
  [location, "is", "between", a, "and", b] -> Between location a b

parseCoords = (both readSigned) . (splitOn1 ',')

model instructions = do
  let names = allNames instructions

  vars <-
    Map.fromList
      <$> mapM
        ( \n -> do
            x <- sReal (n ++ "_x")
            y <- sReal (n ++ "_y")
            pure (n, (x, y))
        )
        names

  mapM_ (post vars) instructions

post vars (At location (x, y)) = do
  let (lx, ly) = vars Map.! location
  constrain $ lx .== fromIntegral x .&& ly .== fromIntegral y
post vars (From location (dx, dy) o) = do
  let (lx, ly) = vars Map.! location
  let (ox, oy) = vars Map.! o
  constrain $ lx .== fromIntegral dx + ox .&& ly .== fromIntegral dy + oy
post vars (Between location a b) = do
  let (lx, ly) = vars Map.! location
  let (ax, ay) = vars Map.! a
  let (bx, by) = vars Map.! b
  constrain $ 2 * lx .== ax + bx .&& 2 * ly .== ay + by

splitOn1 delimiter string = (before, after)
  where
    before = fst split
    after = drop 1 (snd split)
    split = break (== delimiter) string

both f (a, b) = (f a, f b)

readSigned ('+' : rest) = read rest
readSigned rest = read rest
