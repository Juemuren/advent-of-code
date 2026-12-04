import Data.List (find, nub, transpose, unfoldr)
import Data.Maybe (fromMaybe)

chunksOf :: Int -> [a] -> [[a]]
chunksOf k = unfoldr step
  where
    step [] = Nothing
    step xs = Just (splitAt k xs)

valid :: String -> Int -> Bool
valid s k =
  all
    ((<= 1) . length . nub . filter (/= '?'))
    (transpose (chunksOf k s))

minPeriod :: String -> Int
minPeriod s =
  fromMaybe (length s) $
    find (valid s) [1 .. length s]

part1 :: String -> Int
part1 = sum . map minPeriod . lines

part2 :: String -> Int
part2 = minPeriod . concat . lines

main :: IO ()
main = do
  text <- readFile "input.txt"
  print $ part1 text
  print $ part2 text
