import Data.Map.Lazy qualified as M
import Data.Ratio (denominator, numerator)

type Point = (Rational, Rational)

data Expr
  = At Point
  | From Point String
  | Between String String
  deriving (Show)

parseNumber :: String -> Rational
parseNumber ('+' : xs) = parseNumber xs
parseNumber xs = fromInteger (read xs)

parsePoint :: String -> Point
parsePoint s =
  let (x, _ : y) = break (== ',') s
   in (parseNumber x, parseNumber y)

parse :: String -> (String, Expr)
parse line =
  case words line of
    [n, "is", "at", p] ->
      (n, At (parsePoint p))
    [n, "is", p, "from", ref] ->
      (n, From (parsePoint p) ref)
    [n, "is", "between", a, "and", b] ->
      (n, Between a b)
    _ -> error "Invalid instruction"

add :: Point -> Point -> Point
add (x, y) (a, b) = (x + a, y + b)

midpoint :: Point -> Point -> Point
midpoint (x, y) (a, b) =
  ((x + a) / 2, (y + b) / 2)

part1 :: String -> Point
part1 input = points M.! "SHOVEL"
  where
    rules =
      M.fromList $
        map parse $
          filter (not . null . words) $
            lines input

    points = M.map eval rules

    eval (At p) = p
    eval (From offset ref) =
      add offset (points M.! ref)
    eval (Between a b) =
      midpoint (points M.! a) (points M.! b)

format :: Rational -> String
format x
  | denominator x == 1 = show (numerator x)
  | otherwise =
      show (numerator x)
        ++ "/"
        ++ show (denominator x)

main :: IO ()
main = do
  (x, y) <- part1 <$> readFile "input.txt"
  putStrLn $ format x ++ "," ++ format y
