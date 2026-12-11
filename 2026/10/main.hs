{-# LANGUAGE ImportQualifiedPost #-}

import Data.Bits (setBit, testBit)
import Data.Char (isSpace)
import Data.List (foldl', sort)
import Data.Map.Strict qualified as M
import Data.Sequence qualified as Q
import Data.Set qualified as S

type Pos = (Int, Int)

type Direction = (Int, Int)

type State = [Pos]

type Distance = Maybe Int

type Distances = M.Map Pos Int

type DistanceMatrix = [[Distance]]

data Region = Region
  { paths :: S.Set Pos,
    robots :: [Pos],
    shelters :: S.Set Pos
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
      robots = sort [p | (p, '@') <- cells],
      shelters = S.fromList [p | (p, 'S') <- cells]
    }
  where
    cells =
      [ ((x, y), c)
      | (y, row) <- zip [0 ..] rows,
        (x, c) <- zip [0 ..] row
      ]

parseInput :: String -> [Region]
parseInput = map parseRegion . splitRegions

-- Geometry

directions :: [Direction]
directions =
  [ (0, -1), -- U
    (0, 1), -- D
    (-1, 0), -- L
    (1, 0) -- R
  ]

add :: Pos -> Direction -> Pos
add (x, y) (dx, dy) = (x + dx, y + dy)

neighbors :: Pos -> [Pos]
neighbors p = map (add p) directions

-- Multi-source BFS

bfs :: S.Set Pos -> [Pos] -> Distances
bfs walkable starts =
  go (Q.fromList starts) initial
  where
    initial = M.fromList [(p, 0) | p <- starts]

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

-- Common solution combinator

solve :: (Region -> Maybe Int) -> [Region] -> Maybe Integer
solve solveRegion =
  fmap (product . map toInteger)
    . traverse solveRegion

-- Part 1: Minimum-cost assignment

distanceMatrix :: Region -> DistanceMatrix
distanceMatrix region =
  [ map (`M.lookup` distances) targets
  | robot <- robots region,
    let distances = bfs (paths region) [robot]
  ]
  where
    targets = S.toList (shelters region)

-- Bitmask DP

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

part1 :: [Region] -> Maybe Integer
part1 = solve (minAssignment . distanceMatrix)

-- Part 2: Broadcast movement

broadcast :: Region -> Direction -> State -> State
broadcast region dir@(dx, dy) =
  S.toAscList . moveAll . S.fromList
  where
    projection (x, y) = x * dx + y * dy

    moveAll occupied =
      foldl' move occupied ordered
      where
        ordered =
          map snd
            . reverse
            . sort
            $ [(projection p, p) | p <- S.toList occupied]

    move occupied p
      | S.member target (paths region),
        S.notMember target occupied =
          S.insert target (S.delete p occupied)
      | otherwise = occupied
      where
        target = add p dir

successors :: Region -> State -> [State]
successors region state =
  [ next
  | dir <- directions,
    let next = broadcast region dir state,
    next /= state
  ]

isGoal :: Region -> State -> Bool
isGoal region =
  all (`S.member` shelters region)

-- Distance to the nearest shelter

shelterDistances :: Region -> Distances
shelterDistances region =
  bfs (paths region) (S.toList (shelters region))

-- Admissible and consistent A* heuristic

heuristic :: Distances -> State -> Maybe Int
heuristic dist =
  fmap (maximum . (0 :))
    . traverse (`M.lookup` dist)

-- A* search

type Entry = (Int, Int, State)

type Frontier = S.Set Entry

type Costs = M.Map State Int

aStar :: Region -> Maybe Int
aStar region = do
  h <- heuristic dist start
  search
    (S.singleton (h, 0, start))
    (M.singleton start 0)
  where
    start = robots region
    dist = shelterDistances region

    search :: Frontier -> Costs -> Maybe Int
    search frontier costs =
      case S.minView frontier of
        Nothing -> Nothing
        Just ((_, g, state), rest)
          | M.lookup state costs /= Just g ->
              search rest costs
          | isGoal region state ->
              Just g
          | otherwise ->
              let (frontier', costs') =
                    foldl'
                      (relax (g + 1))
                      (rest, costs)
                      (successors region state)
               in search frontier' costs'

    relax ::
      Int ->
      (Frontier, Costs) ->
      State ->
      (Frontier, Costs)
    relax g acc@(frontier, costs) state =
      case M.lookup state costs of
        Just old | old <= g -> acc
        _ ->
          case heuristic dist state of
            Nothing -> acc
            Just h ->
              ( S.insert (g + h, g, state) frontier,
                M.insert state g costs
              )

part2 :: [Region] -> Maybe Integer
part2 = solve aStar

-- Main

main :: IO ()
main = do
  regions <- parseInput <$> readFile "input.txt"

  putStrLn $ "Part 1: " ++ showResult (part1 regions)
  putStrLn $ "Part 2: " ++ showResult (part2 regions)
  where
    showResult = maybe "No solution" show
