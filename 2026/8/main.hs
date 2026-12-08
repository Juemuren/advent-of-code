import Data.Char (isSpace)
import Data.List (dropWhileEnd)

startOffset :: Integer
startOffset = 100_000_000_000_000

parseInput :: String -> (String, Integer, Integer)
parseInput input =
  case map parseLine (lines input) of
    [seed, start, len] -> (seed, read start, read len)
    _ -> error "Invalid input"
  where
    parseLine = trim . drop 1 . dropWhile (/= ':')
    trim = dropWhileEnd isSpace . dropWhile isSpace

integerSquareRoot :: Integer -> Integer
integerSquareRoot x
  | x < 0 = error "Negative square root"
  | x < 2 = x
  | otherwise = go x
  where
    go n
      | m >= n = n
      | otherwise = go m
      where
        m = (n + x `div` n) `div` 2

steps :: Integer -> Integer
steps d =
  let n = (integerSquareRoot (8 * d + 1) - 1) `div` 2
   in if n * (n + 1) `div` 2 < d then n + 1 else n

password :: String -> Integer -> Integer -> String
password seed start len =
  map charAt [start .. start + len - 1]
  where
    m = toInteger (length seed)

    charAt p
      | p <= m = seed !! fromInteger (p - 1)
      | otherwise =
          let n = steps (p - m)
              r = p - m - n * (n - 1) `div` 2
           in charAt (2 * n - r)

part1 :: String -> Integer -> Integer -> String
part1 = password

part2 :: String -> Integer -> Integer -> String
part2 seed start = password seed (start + startOffset)

main :: IO ()
main = do
  (seed, start, len) <- parseInput <$> readFile "input.txt"
  putStrLn $ part1 seed start len
  putStrLn $ part2 seed start len
