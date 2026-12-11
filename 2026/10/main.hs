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

type Distances = M.Map Pos Int

type DistanceMatrix = [[Maybe Int]]

type DistanceTables = [Distances]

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
  [(0, -1), (0, 1), (-1, 0), (1, 0)]

add :: Pos -> Direction -> Pos
add (x, y) (dx, dy) = (x + dx, y + dy)

neighbors :: Pos -> [Pos]
neighbors p = map (add p) directions

-- BFS

bfs :: S.Set Pos -> Pos -> Distances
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

-- Precomputed distance tables

distanceTables :: Region -> DistanceTables
distanceTables region =
  map (bfs (paths region)) (S.toList (shelters region))

distanceMatrix :: DistanceTables -> State -> DistanceMatrix
distanceMatrix tables state =
  [ map (M.lookup p) tables
  | p <- state
  ]

-- Generalized minimum-cost assignment
--
-- (+) : minimum total distance
-- max : minimum bottleneck distance

minAssignment ::
  (Int -> Int -> Int) ->
  DistanceMatrix ->
  Maybe Int
minAssignment combine =
  minimumMaybe . M.elems . foldl' step initial
  where
    initial :: M.Map Integer Int
    initial = M.singleton 0 0

    step dp row =
      M.fromListWith
        min
        [ (setBit mask j, combine cost d)
        | (mask, cost) <- M.toList dp,
          (j, Just d) <- zip [0 ..] row,
          not (testBit mask j)
        ]

    minimumMaybe [] = Nothing
    minimumMaybe xs = Just (minimum xs)

assignment ::
  (Int -> Int -> Int) ->
  DistanceTables ->
  State ->
  Maybe Int
assignment combine tables =
  minAssignment combine . distanceMatrix tables

-- Broadcast movement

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

-- Generic A* search

aStar ::
  (State -> [State]) ->
  (State -> Maybe Int) ->
  (State -> Bool) ->
  State ->
  Maybe Int
aStar next heuristic goal start = do
  h <- heuristic start
  search
    (S.singleton (h, 0, start))
    (M.singleton start 0)
  where
    search frontier costs =
      case S.minView frontier of
        Nothing -> Nothing
        Just ((_, g, state), rest)
          | M.lookup state costs /= Just g ->
              search rest costs
          | goal state ->
              Just g
          | otherwise ->
              let (frontier', costs') =
                    foldl'
                      (relax (g + 1))
                      (rest, costs)
                      (next state)
               in search frontier' costs'

    relax g acc@(frontier, costs) state =
      case M.lookup state costs of
        Just old | old <= g -> acc
        _ ->
          case heuristic state of
            Nothing -> acc
            Just h ->
              ( S.insert (g + h, g, state) frontier,
                M.insert state g costs
              )

-- Shared preprocessing

type PreparedRegion = (Region, DistanceTables)

prepare :: Region -> PreparedRegion
prepare region = (region, distanceTables region)

-- Common solution combinator

solve ::
  (PreparedRegion -> Maybe Int) ->
  [PreparedRegion] ->
  Maybe Integer
solve solveRegion =
  fmap (product . map toInteger)
    . traverse solveRegion

-- Part 1: Min-plus assignment

part1 :: [PreparedRegion] -> Maybe Integer
part1 = solve $ \(region, tables) ->
  assignment (+) tables (robots region)

-- Part 2: A* with min-max assignment heuristic

part2 :: [PreparedRegion] -> Maybe Integer
part2 = solve $ \(region, tables) ->
  aStar
    (successors region)
    (assignment max tables)
    (isGoal region)
    (robots region)

-- Main

main :: IO ()
main = do
  regions <- map prepare . parseInput <$> readFile "input.txt"

  putStrLn $ "Part 1: " ++ showResult (part1 regions)
  putStrLn $ "Part 2: " ++ showResult (part2 regions)
  where
    showResult = maybe "No solution" show
