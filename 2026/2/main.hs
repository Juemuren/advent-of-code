import Data.Char (isSpace)
import Data.List (dropWhileEnd, elemIndex)
import Data.Maybe (fromJust)

pattern' :: String
pattern' = "roygbv"

start :: Char
start = 'r'

index :: Char -> Int
index c = fromJust $ elemIndex c pattern'

strip :: String -> String
strip = dropWhileEnd isSpace . dropWhile isSpace

part1 :: String -> Int
part1 program =
  sum $ zipWith step xs (drop 1 xs)
  where
    xs = map index (start : strip program)
    step a b = (b - a - 1) `mod` length pattern' + 1

part2 :: String -> Int
part2 program =
  length pattern' * length xs - maximum (0 : xs)
  where
    xs = map index (strip program)

main :: IO ()
main = do
  program <- readFile "input.txt"
  print $ part1 program
  print $ part2 program
