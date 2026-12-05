import Data.Char (isDigit)
import Data.List (stripPrefix)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Numeric (showOct)

type Endo a = a -> a

type Button = Endo Integer

type Buttons = [Button]

type States = Set Integer

limit :: Integer
limit = 9999

maxPresses :: Int
maxPresses = 3

parseButton :: String -> Button
parseButton "oct" = \x -> read (showOct x "")
parseButton "bksp" = (`div` 10)
parseButton ('*' : a) = (* read a)
parseButton ('/' : a) = (`div` read a)
parseButton s
  | (a, '-' : '>' : b) <- break (== '-') s =
      read
        . Text.unpack
        . Text.replace (Text.pack a) (Text.pack b)
        . Text.pack
        . show
  | not (null s) && all isDigit s =
      \x -> read (show x ++ s)
  | otherwise =
      error ("Unknown button: " ++ s)

parse :: String -> Buttons
parse =
  map parseButton
    . extract
  where
    extract s =
      case break (== '[') s of
        (_, '[' : rest) ->
          case break (== ']') rest of
            (button, ']' : remaining) ->
              button : extract remaining
            _ -> []
        _ -> []

bounded :: Button -> Button
bounded f x =
  let y = f x
   in if y <= limit then y else x

expand :: Buttons -> Endo States
expand buttons states =
  states
    `Set.union` Set.fromList
      [ f x
      | x <- Set.toList states,
        f <- buttons
      ]

fixedPoint :: (Eq a) => Endo a -> a -> a
fixedPoint f x
  | x == y = x
  | otherwise = fixedPoint f y
  where
    y = f x

part1 :: String -> Integer
part1 text =
  sum $
    iterate
      (expand $ parse text)
      (Set.singleton 0)
      !! maxPresses

part2 :: String -> Integer
part2 =
  sum
    . flip fixedPoint (Set.singleton 0)
    . expand
    . map bounded
    . parse

main :: IO ()
main = do
  text <- readFile "input.txt"
  print (part1 text)
  print (part2 text)
