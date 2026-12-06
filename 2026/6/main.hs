import Data.IntMap.Strict qualified as M
import Data.IntSet qualified as S
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)

type Graph = M.IntMap S.IntSet

type Point = (Int, Int)

type Positions = M.IntMap Point

type Distances = M.IntMap Int

anchors :: Positions
anchors =
  M.fromList
    [ (1, (47, 30)),
      (2, (29, 59)),
      (3, (56, 35))
    ]

targetId :: Int
targetId = 2026

isqrt :: Int -> Int
isqrt = floor . sqrt . fromIntegral

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn c rest

parse :: String -> Graph
parse text =
  M.fromListWith
    S.union
    [ (u, S.singleton v)
    | line <- lines text,
      words line /= [],
      let [src, targets] = splitOn '-' line,
      let a = read src,
      b <- map read (splitOn ',' targets),
      (u, v) <- [(a, b), (b, a)]
    ]

bfs :: Graph -> Int -> Distances
bfs graph start = go M.empty (S.singleton start) 0
  where
    go distances frontier depth
      | S.null frontier = distances
      | otherwise = go distances' frontier' (depth + 1)
      where
        distances' =
          M.union distances $
            M.fromSet (const depth) frontier

        frontier' =
          S.unions
            [ graph M.! u
            | u <- S.toList frontier
            ]
            `S.difference` M.keysSet distances'

locate :: Graph -> Positions
locate graph = M.mapWithKey position da
  where
    m = isqrt (M.size graph) - 1

    corners =
      [ v
      | (v, ns) <- M.toList graph,
        S.size ns == 2
      ]

    da =
      bfs graph $
        fromMaybe
          (error "No corner found")
          (listToMaybe corners)

    db =
      bfs graph $
        fromMaybe
          (error "No adjacent corner found")
          (find (\v -> da M.! v == m) corners)

    position v a =
      let b = db M.! v
       in ((a - b + m) `div` 2, (a + b - m) `div` 2)

part1 :: String -> Int
part1 text =
  fst $
    fromMaybe
      (error "No center found")
      (find ((== (mid, mid)) . snd) (M.toList positions))
  where
    positions = locate (parse text)
    mid = isqrt (M.size positions) `div` 2

part2 :: String -> Point
part2 text = valid (positions M.! targetId)
  where
    positions = locate (parse text)

    (ox, oy) = positions M.! 1
    (ax, ay) = anchors M.! 1

    transform swap sx sy (x, y) =
      let dx = x - ox
          dy = y - oy
          (u, v) = if swap then (dy, dx) else (dx, dy)
       in (ax + sx * u, ay + sy * v)

    candidates =
      [ transform swap sx sy
      | swap <- [False, True],
        sx <- [-1, 1],
        sy <- [-1, 1]
      ]

    valid =
      fromMaybe
        (error "No valid transformation found")
        (find matches candidates)

    matches f =
      all
        (\(v, p) -> f (positions M.! v) == p)
        (M.toList anchors)

main :: IO ()
main = do
  text <- readFile "input.txt"
  print (part1 text)

  let (x, y) = part2 text
  putStrLn $ show x ++ "," ++ show y
