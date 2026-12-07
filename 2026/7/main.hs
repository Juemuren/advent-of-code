import Data.List (foldl')
import Data.Map.Strict qualified as M
import Data.Ratio (denominator, numerator)

-- Domain types

type Name = String

type Coefficients = M.Map Name Rational

type Input = [Equation]

type Basis = M.Map Name Equation

type Solution = M.Map Name Point

data Point = Point !Rational !Rational
  deriving (Show, Eq)

data Equation = Equation
  { coefficients :: !Coefficients,
    constant :: !Point
  }
  deriving (Show, Eq)

-- Constants

origin :: Point
origin = Point 0 0

shovel, target :: Name
shovel = "SHOVEL"
target = "X"

-- Point operations

scale :: Rational -> Point -> Point
scale k (Point x y) = Point (k * x) (k * y)

sub :: Point -> Point -> Point
sub (Point x y) (Point a b) = Point (x - a) (y - b)

-- Parsing

parsePoint :: String -> Point
parsePoint s = Point (number x) (number y)
  where
    (x, _ : y) = break (== ',') s
    number = fromInteger . read . dropWhile (== '+')

equation :: [(Name, Rational)] -> Point -> Equation
equation terms =
  Equation (M.filter (/= 0) $ M.fromListWith (+) terms)

parseLine :: String -> Equation
parseLine s = case words s of
  [a, "is", "at", p] ->
    equation [(a, 1)] (parsePoint p)
  [a, "is", d, "from", b] ->
    equation [(a, 1), (b, -1)] (parsePoint d)
  [a, "is", "between", b, "and", c] ->
    equation [(a, 2), (b, -1), (c, -1)] origin
  _ -> error $ "Invalid instruction: " ++ s

parseInput :: String -> Input
parseInput =
  map parseLine . filter (not . null . words) . lines

-- Equation operations

normalize :: Rational -> Equation -> Equation
normalize k (Equation cs p) =
  Equation (M.map (/ k) cs) (scale (recip k) p)

subtractScaled :: Rational -> Equation -> Equation -> Equation
subtractScaled k (Equation as p) (Equation bs q) =
  Equation
    (M.filter (/= 0) $ M.unionWith (+) as (M.map (* (-k)) bs))
    (sub p $ scale k q)

-- Gaussian elimination

insertEquation :: Basis -> Equation -> Basis
insertEquation basis eq@(Equation cs p)
  | Just (v, k) <- M.lookupMin cs,
    Just row <- M.lookup v basis =
      insertEquation basis (subtractScaled k eq row)
  | Just (v, k) <- M.lookupMin cs =
      M.insert v (normalize k eq) basis
  | p == origin = basis
  | otherwise = error "Inconsistent equations"

eliminate :: Input -> Basis
eliminate = foldl' insertEquation M.empty

-- Back substitution

backSubstitute :: Basis -> Basis
backSubstitute = foldl' step M.empty . M.toDescList
  where
    step rows (v, eq) =
      M.insert v (foldl' (cancel rows) eq dependencies) rows
      where
        dependencies = M.keys (coefficients eq)

    cancel rows eq v
      | Just row <- M.lookup v rows,
        Just k <- M.lookup v (coefficients eq) =
          subtractScaled k eq row
      | otherwise = eq

-- Solver

extract :: Equation -> Maybe Point
extract (Equation cs p)
  | M.size cs == 1 = Just p
  | otherwise = Nothing

solve :: Input -> Solution
solve = M.mapMaybe extract . backSubstitute . eliminate

locate :: Name -> Solution -> Point
locate name =
  maybe (error $ "Undetermined location: " ++ name) id
    . M.lookup name

part1 :: Solution -> Point
part1 = locate shovel

part2 :: Solution -> Point
part2 = locate target

-- Output

formatPoint :: Point -> String
formatPoint (Point x y) = format x ++ "," ++ format y
  where
    format n
      | denominator n == 1 = show (numerator n)
      | otherwise = show (numerator n) ++ "/" ++ show (denominator n)

main :: IO ()
main = do
  solution <- solve . parseInput <$> readFile "input.txt"
  putStrLn $ formatPoint (part1 solution)
  putStrLn $ formatPoint (part2 solution)
