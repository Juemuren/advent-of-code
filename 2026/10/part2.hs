import Data.Char (isSpace)
import Data.List (foldl', sort)
import Data.Map.Strict qualified as M
import Data.Sequence qualified as Q
import Data.Set qualified as S

type Pos = (Int, Int)

type Direction = (Int, Int)

type State = [Pos]

type Distances = M.Map Pos Int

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

-- Broadcast transition
--
-- Robots are processed from front to back in the
-- movement direction, allowing them to follow one
-- another without occupying the same cell.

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

-- Multi-source BFS:
-- distance from every position to its nearest shelter.

shelterDistances :: Region -> Distances
shelterDistances region =
  go (Q.fromList starts) initial
  where
    starts = S.toList (shelters region)

    initial = M.fromList [(p, 0) | p <- starts]

    go queue dist =
      case Q.viewl queue of
        Q.EmptyL -> dist
        p Q.:< rest ->
          let d = dist M.! p

              next =
                [ q
                | q <- neighbors p,
                  S.member q (paths region),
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

-- Admissible and consistent A* heuristic

heuristic :: Distances -> State -> Maybe Int
heuristic dist =
  fmap (maximum . (0 :))
    . traverse (`M.lookup` dist)

-- A* search
--
-- Priority queue entries: (f, g, state)
-- g = actual cost
-- f = g + heuristic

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

-- Solution

solveRegion :: Region -> Maybe Int
solveRegion = aStar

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
    Nothing -> putStrLn "No solution"
