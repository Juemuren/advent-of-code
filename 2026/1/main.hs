import Data.List (sort, group, sortOn)
import Data.Ord (Down(..))

amount :: Int
amount = 3

solve :: String -> Integer
solve =
    product
    . take amount
    . map fst
    . sortOn (Down . snd)
    . map (\xs -> (head xs, length xs))
    . group
    . sort
    . map read
    . words

main :: IO ()
main = readFile "input.txt" >>= print . solve
