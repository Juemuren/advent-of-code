import Data.Set (Set)
import Data.Set qualified as Set

type Point = (Int, Int)

parse :: String -> Set Point
parse input =
  Set.fromList
    [ (x, y)
    | (y, line) <- zip [0 ..] (lines input),
      (x, char) <- zip [0 ..] line,
      char == '#'
    ]

part1 :: Set Point -> Int
part1 trees =
  length
    [ ()
    | (x, y) <- Set.toList trees,
      (u, v) <- Set.toList trees,
      u > x,
      u - x == v - y,
      Set.member (u, y) trees,
      Set.member (x, v) trees
    ]

part2 :: Set Point -> Int
part2 trees =
  length
    [ ()
    | (x, y) <- Set.toList trees,
      (u, v) <- Set.toList trees,
      let dx = u - x,
      let dy = v - y,
      dx > 0,
      dy >= 0,
      Set.member (x - dy, y + dx) trees,
      Set.member (u - dy, v + dx) trees
    ]

main :: IO ()
main = do
  trees <- parse <$> readFile "input.txt"
  print $ part1 trees
  print $ part2 trees
