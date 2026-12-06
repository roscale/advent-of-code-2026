import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set (Set, empty)
import Data.Set qualified as Set

main = do
  instructions <- lines <$> readFile "input.txt"
  let links = map parseLine instructions
  let mesh = expand links
  let meshCenter = until (\m -> length m == 1) removeBorder mesh
  let center = fst $ Maybe.fromJust $ Map.lookupMin meshCenter

  print center

  let circles =
        [ circle (47, 30) (dist mesh 1 2026),
          circle (29, 59) (dist mesh 2 2026),
          circle (56, 35) (dist mesh 3 2026)
        ]

  print $ foldl1 Set.intersection circles

dist :: Mesh -> Int -> Int -> Int
dist mesh from to = bfs 0 (Set.singleton from) (Set.singleton from)
  where
    bfs d frontier visited =
      if Set.member to frontier
        then d
        else bfs (d + 1) next (Set.union visited next)
      where
        next = Set.difference (Set.unions [Map.findWithDefault Set.empty n mesh | n <- Set.toList frontier]) visited

circle (cx, cy) d =
  Set.fromList
    [ (x, y)
    | x <- [cx - d .. cx + d],
      y <- [cy - d .. cy + d],
      abs (x - cx) + abs (y - cy) == d
    ]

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
