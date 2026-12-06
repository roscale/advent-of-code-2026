import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set, empty)
import Data.Set qualified as Set
import qualified Data.Maybe as Maybe

main = do
  instructions <- lines <$> readFile "input.txt"
  let links = map parseLine instructions
  let mesh = expand links
  let meshCenter = until (\m -> length m == 1) removeBorder mesh
  let center = fst $ Maybe.fromJust $ Map.lookupMin meshCenter

  print center


type Mesh = Map Int (Set Int)

type Link = (Int, Set Int)

removeBorder :: Mesh -> Mesh
removeBorder mesh = foldl' remove mesh (Map.toList border)
  where
    remove :: Mesh -> Link -> Mesh
    remove m (node, neighbors) = foldl' deleteNeighbor (Map.delete node m) neighbors
      where
        deleteNeighbor acc neighbor = Map.adjust (Set.delete node) neighbor acc

    border = Map.filter isBorder mesh
    isBorder nodes = length nodes < 4

expand :: [Link] -> Mesh
expand links = foldl' accumulate Map.empty links
  where
    accumulate map link = Map.unionWith Set.union map (expandLink link)

expandLink :: Link -> Mesh
expandLink (from, to) = Map.union leftToRight rightToLeft
  where
    leftToRight = Map.fromList [(from, to)]
    rightToLeft = Map.fromList $ map (\n -> (n, Set.singleton from)) (Set.toList to)

parseLine :: String -> Link
parseLine line = (read from, Set.fromList to)
  where
    (from, rest) = splitOn1 '-' line
    to = map read $ splitOn ',' rest

splitOn delimiter string = case splitOn1 delimiter string of
  (before, []) -> [before]
  (before, after) -> before : splitOn delimiter after

splitOn1 delimiter string = (before, after)
  where
    before = fst split
    after = drop 1 (snd split)
    split = break (== delimiter) string
