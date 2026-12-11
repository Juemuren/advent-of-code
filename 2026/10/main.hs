import Data.Bits (setBit, testBit)
import Data.Char (isSpace)
import Data.List (foldl')
import Data.Map.Strict qualified as M
import Data.Sequence qualified as Q
import Data.Set qualified as S

type Pos = (Int, Int)

type Distance = Maybe Int

type DistanceMatrix = [[Distance]]

data Region = Region
  { paths :: S.Set Pos,
    robots :: [Pos],
    shelters :: [Pos]
  }
  deriving (Show)

-- Input parsing

splitRegions :: String -> [[String]]
splitRegions =
  filter (not . null) . foldr step [[]] . lines
  where
    step line (r : rs)
      | all isSpace line = [] : r : rs
      | otherwise = (line : r) : rs
    step _ [] = []

parseRegion :: [String] -> Region
parseRegion rows =
  Region
    { paths = S.fromList [p | (p, c) <- cells, c `elem` ".@S"],
      robots = [p | (p, '@') <- cells],
      shelters = [p | (p, 'S') <- cells]
    }
  where
    cells =
      [ ((x, y), c)
      | (y, row) <- zip [0 ..] rows,
        (x, c) <- zip [0 ..] row
      ]

-- Graph traversal

neighbors :: Pos -> [Pos]
neighbors (x, y) =
  [ (x + 1, y),
    (x - 1, y),
    (x, y + 1),
    (x, y - 1)
  ]

bfs :: S.Set Pos -> Pos -> M.Map Pos Int
bfs walkable start =
  go (Q.singleton start) (M.singleton start 0)
  where
    go queue dist =
      case Q.viewl queue of
        Q.EmptyL -> dist
        p Q.:< rest ->
          let d = dist M.! p

              next =
                [ q
                | q <- neighbors p,
                  S.member q walkable,
                  M.notMember q dist
                ]

              dist' =
                foldl'
                  (\m q -> M.insert q (d + 1) m)
                  dist
                  next

              queue' =
                rest Q.>< Q.fromList next
           in go queue' dist'

-- Distance matrix

distanceMatrix :: Region -> DistanceMatrix
distanceMatrix region =
  [ map (`M.lookup` distances) (shelters region)
  | robot <- robots region,
    let distances = bfs (paths region) robot
  ]

-- Minimum-cost assignment using bitmask DP

minAssignment :: DistanceMatrix -> Maybe Int
minAssignment =
  minimumMaybe . M.elems . foldl' step initial
  where
    initial :: M.Map Integer Int
    initial = M.singleton 0 0

    step dp row =
      M.fromListWith
        min
        [ (setBit mask j, cost + d)
        | (mask, cost) <- M.toList dp,
          (j, Just d) <- zip [0 ..] row,
          not (testBit mask j)
        ]

    minimumMaybe [] = Nothing
    minimumMaybe xs = Just (minimum xs)

-- Solution

solveRegion :: Region -> Maybe Int
solveRegion = minAssignment . distanceMatrix

solve :: String -> Maybe Integer
solve =
  fmap (product . map toInteger)
    . traverse (solveRegion . parseRegion)
    . splitRegions

main :: IO ()
main = do
  input <- readFile "input.txt"
  case solve input of
    Just result -> print result
    Nothing -> putStrLn "No feasible assignment"
