import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Ord (comparing)
import Data.Sequence (Seq, ViewL (..), (><))
import Data.Sequence qualified as Q
import Data.Set (Set)
import Data.Set qualified as S

-- Domain types

type Position = (Int, Int)

data Direction = U | D | L | R
  deriving (Eq, Ord, Show, Enum, Bounded)

data Tile
  = Vertical
  | Horizontal
  | DownRight
  | DownLeft
  | UpRight
  | UpLeft
  | Wall
  | Unknown
  deriving (Eq, Ord, Show)

type Shape = Set Direction

type Board = Map Position Tile

data Edge = Edge !Position !Position
  deriving (Eq, Ord, Show)

type Edges = Set Edge

type Graph = Map Position Edges

data State = State
  { required :: !Edges,
    possible :: !Edges
  }
  deriving (Eq, Show)

-- Constants

pipes :: [Tile]
pipes =
  [ Vertical,
    Horizontal,
    DownRight,
    DownLeft,
    UpRight,
    UpLeft
  ]

directions :: [Direction]
directions = [minBound .. maxBound]

shape :: Tile -> Shape
shape Vertical = S.fromList [U, D]
shape Horizontal = S.fromList [L, R]
shape DownRight = S.fromList [D, R]
shape DownLeft = S.fromList [D, L]
shape UpRight = S.fromList [U, R]
shape UpLeft = S.fromList [U, L]
shape _ = S.empty

tiles :: Map Shape Tile
tiles = M.fromList [(shape t, t) | t <- pipes]

cost :: Tile -> Int
cost Vertical = 2
cost Horizontal = 3
cost DownRight = 5
cost DownLeft = 7
cost UpRight = 11
cost UpLeft = 13
cost _ = 0

opposite :: Direction -> Direction
opposite U = D
opposite D = U
opposite L = R
opposite R = L

move :: Position -> Direction -> Position
move (r, c) U = (r - 1, c)
move (r, c) D = (r + 1, c)
move (r, c) L = (r, c - 1)
move (r, c) R = (r, c + 1)

neighbors :: Position -> [(Direction, Position)]
neighbors p = [(d, move p d) | d <- directions]

-- Board utilities

decode :: Char -> Tile
decode '|' = Vertical
decode '-' = Horizontal
decode 'F' = DownRight
decode '7' = DownLeft
decode 'L' = UpRight
decode 'J' = UpLeft
decode '#' = Wall
decode '.' = Unknown
decode c = error $ "Invalid tile: " ++ [c]

parse :: String -> Board
parse text =
  M.fromList
    [ ((r, c), decode ch)
    | (r, row) <- zip [0 ..] (lines trimmed),
      (c, ch) <- zip [0 ..] row
    ]
  where
    trimmed = dropWhileEnd isSpace (dropWhile isSpace text)

get :: Board -> Position -> Tile
get board p = M.findWithDefault Wall p board

printTime :: Board -> Int
printTime = M.foldlWithKey' step 0
  where
    step acc (r, c) t =
      acc + cost t * (1 + r + 1000 * c)

-- Local deduction

candidates :: Board -> Position -> [Tile]
candidates board p = filter compatible pipes
  where
    constraints =
      [ (d, opposite d `S.member` shape t)
      | (d, q) <- neighbors p,
        let t = get board q,
        t /= Unknown
      ]

    compatible t =
      all
        ( \(d, connected) ->
            (d `S.member` shape t) == connected
        )
        constraints

solveBoard :: Board -> Board
solveBoard board = go board initialQueue
  where
    initialQueue =
      Q.fromList $ M.keys $ M.filter (== Unknown) board

    go :: Board -> Seq Position -> Board
    go b queue =
      case Q.viewl queue of
        EmptyL -> b
        p :< rest
          | get b p /= Unknown ->
              go b rest
          | otherwise ->
              case candidates b p of
                [t] ->
                  let b' = M.insert p t b

                      next =
                        Q.fromList
                          [ q
                          | (_, q) <- neighbors p,
                            get b' q == Unknown
                          ]
                   in go b' (rest >< next)
                _ -> go b rest

-- Graph construction

edge :: Position -> Position -> Edge
edge a b = Edge (min a b) (max a b)

endpoints :: Edge -> [Position]
endpoints (Edge a b) = [a, b]

other :: Edge -> Position -> Position
other (Edge a b) p
  | p == a = b
  | otherwise = a

buildGraph :: Board -> Graph
buildGraph board =
  M.mapWithKey incidentEdges $
    M.filter (/= Wall) board
  where
    incidentEdges p _ =
      S.fromList
        [ edge p q
        | (_, q) <- neighbors p,
          get board q /= Wall
        ]

tileEdges :: Position -> Tile -> Edges
tileEdges p t =
  S.fromList
    [ edge p (move p d)
    | d <- S.toList (shape t)
    ]

initialState :: Board -> Graph -> State
initialState board graph = State req poss
  where
    known =
      M.fromList
        [ (p, tileEdges p t)
        | p <- M.keys graph,
          let t = get board p,
          t /= Unknown
        ]

    req = S.unions (M.elems known)

    allEdges = S.unions (M.elems graph)

    allowed e p =
      maybe True (S.member e) (M.lookup p known)

    poss =
      S.filter
        (\e -> all (allowed e) (endpoints e))
        allEdges

restore :: Board -> Edges -> Maybe Board
restore board req = M.traverseWithKey restoreTile board
  where
    restoreTile _ Wall = Just Wall
    restoreTile p _ =
      M.lookup restoredShape tiles
      where
        restoredShape =
          S.fromList
            [ d
            | (d, q) <- neighbors p,
              edge p q `S.member` req
            ]

-- Constraint propagation

propagate :: Graph -> State -> [Position] -> Maybe State
propagate graph initial seeds = do
  guard (required initial `S.isSubsetOf` possible initial)
  go initial (Q.fromList seeds)
  where
    go :: State -> Seq Position -> Maybe State
    go state queue =
      case Q.viewl queue of
        EmptyL -> Just state
        p :< rest -> do
          let State req poss = state

              incident = graph M.! p

              must = incident `S.intersection` req
              may = incident `S.intersection` poss

              undecided = may S.\\ must

              enqueue es =
                rest
                  >< Q.fromList
                    [ other e p
                    | e <- S.toList es
                    ]

          guard (S.size must <= 2)
          guard (S.size may >= 2)

          if S.size must == 2
            then
              go
                (State req (poss S.\\ undecided))
                (enqueue undecided)
            else
              if S.size may == 2
                then
                  go
                    (State (req `S.union` undecided) poss)
                    (enqueue undecided)
                else
                  go state rest

-- Cycle constraints

components :: Graph -> Edges -> [Set Position]
components graph req = go (M.keysSet graph)
  where
    adjacent p =
      [ other e p
      | e <-
          S.toList $
            (graph M.! p) `S.intersection` req
      ]

    flood :: Set Position -> [Position] -> Set Position
    flood seen [] = seen
    flood seen (p : rest)
      | p `S.member` seen =
          flood seen rest
      | otherwise =
          flood
            (S.insert p seen)
            (adjacent p ++ rest)

    go remaining =
      case S.lookupMin remaining of
        Nothing -> []
        Just p ->
          let component = flood S.empty [p]
           in component : go (remaining S.\\ component)

preventSubcycles :: Graph -> State -> Maybe State
preventSubcycles graph state = do
  forbidden <- S.unions <$> traverse inspect comps

  pure
    state
      { possible = poss S.\\ forbidden
      }
  where
    req = required state
    poss = possible state

    total = M.size graph

    comps = components graph req

    degree p =
      S.size $ (graph M.! p) `S.intersection` req

    inspect component
      | S.size component == 1 =
          Just S.empty
      | otherwise =
          case filter ((== 1) . degree) (S.toList component) of
            -- Closed cycle
            [] -> do
              guard (S.size component == total)
              pure S.empty

            -- Open path
            [a, b]
              | S.size component < total ->
                  pure $ S.singleton (edge a b)
              | otherwise ->
                  Just S.empty
            -- Invalid component
            _ -> Nothing

reduceState :: Graph -> State -> [Position] -> Maybe State
reduceState graph state seeds = do
  propagated <- propagate graph state seeds
  reduced <- preventSubcycles graph propagated

  if reduced == propagated
    then
      pure reduced
    else
      let removed =
            possible propagated S.\\ possible reduced

          nextSeeds =
            S.toList $
              S.fromList $
                concatMap endpoints (S.toList removed)
       in reduceState graph reduced nextSeeds

-- Backtracking search

selectEdge :: Graph -> State -> Edge
selectEdge graph (State req poss) =
  S.findMin choices
  where
    unknown = poss S.\\ req

    options =
      [ ( S.size es,
          negate $ S.size (incident `S.intersection` req),
          p,
          es
        )
      | (p, incident) <- M.toList graph,
        let es = incident `S.intersection` unknown,
        not (S.null es)
      ]

    (_, _, _, choices) =
      minimumBy
        (comparing $ \(n, m, p, _) -> (n, m, p))
        options

search :: Graph -> State -> Maybe Edges
search graph initial =
  go initial (M.keys graph)
  where
    go current seeds = do
      state@(State req poss) <-
        reduceState graph current seeds

      if req == poss
        then
          pure req
        else
          let e = selectEdge graph state

              nextSeeds = endpoints e

              include =
                State
                  (S.insert e req)
                  poss

              exclude =
                State
                  req
                  (S.delete e poss)
           in go include nextSeeds
                <|> go exclude nextSeeds

solveCircuit :: Board -> Maybe Board
solveCircuit board = do
  let graph = buildGraph board
      state = initialState board graph

  req <- search graph state

  restore board req

-- Puzzle solutions

part1 :: String -> Int
part1 = printTime . solveBoard . parse

part2 :: String -> Maybe Int
part2 = fmap printTime . solveCircuit . parse

main :: IO ()
main = do
  text <- readFile "input.txt"

  print (part1 text)

  case part2 text of
    Just result -> print result
    Nothing -> error "No valid circuit found"
