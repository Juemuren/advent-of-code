import Data.List (sort, group, sortOn)
import Data.Ord (Down(..))
import qualified Data.List.NonEmpty as NonEmpty

amount :: Int
amount = 3

type Frequency = (Integer, Int)

frequencies :: [Integer] -> [Frequency]
frequencies =
    map (\xs -> (NonEmpty.head xs, NonEmpty.length xs))
    . NonEmpty.group
    . sort

solve :: Ord a => (Int -> a) -> String -> Integer
solve order =
    product
    . take amount
    . map fst
    . sortOn (order . snd)
    . frequencies
    . map read
    . words

part1 :: String -> Integer
part1 = solve Down

part2 :: String -> Integer
part2 = solve id

main :: IO ()
main = do
    s <- readFile "input.txt"
    print $ part1 s
    print $ part2 s
