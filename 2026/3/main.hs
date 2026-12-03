import Data.Set (Set)
import qualified Data.Set as Set

type Point = (Int, Int)

parse :: String -> Set Point
parse input = Set.fromList
    [ (x, y)
    | (y, line) <- zip [0..] (lines input)
    , (x, char) <- zip [0..] line
    , char == '#'
    ]

solve :: Set Point -> Int
solve trees = length
    [ ()
    | (x, y) <- Set.toList trees
    , (u, v) <- Set.toList trees
    , u > x
    , u - x == v - y
    , Set.member (u, y) trees
    , Set.member (x, v) trees
    ]

main :: IO ()
main = readFile "input.txt" >>= print . solve . parse
