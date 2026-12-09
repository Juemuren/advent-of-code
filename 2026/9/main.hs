{-# LANGUAGE BangPatterns #-}

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Array (Array, array, assocs, bounds, listArray, (!), (//))
import Data.Char (isSpace)
import Data.List (dropWhileEnd, foldl', minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Ord (comparing)
import Data.Sequence (ViewL (..), (><))
import Data.Sequence qualified as Q
import Data.Set (Set)
import Data.Set qualified as S

-- Domain types

type Position = (Int, Int)

type Board = Array Position Tile

data Direction = U | D | L | R
  deriving (Eq, Ord, Show)

data Tile
  = Vertical
  | Horizontal
  | DownRight
  | DownLeft
  | UpRight
  | UpLeft
  | Wall
  | Unknown
  deriving (Eq, Show)

type Shape = [Direction]

type Edge = (Position, Position)

type Edges = Set Edge

data Graph = Graph
  { vertices :: ![Position],
    adjacent :: !(Array Position [(Edge, Position)]),
    vertexCount :: !Int
  }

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
directions = [U, D, L, R]

shape :: Tile -> Shape
shape Vertical = [U, D]
shape Horizontal = [L, R]
shape DownRight = [D, R]
shape DownLeft = [D, L]
shape UpRight = [U, R]
shape UpLeft = [U, L]
shape _ = []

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
neighbors p =
  [(d, move p d) | d <- directions]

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
  listArray ((-1, -1), (h, w)) $
    border ++ concatMap pad rows ++ border
  where
    rows =
      lines $
        dropWhileEnd isSpace $
          dropWhile isSpace text

    h = length rows
    w = maximum (0 : map length rows)

    border = replicate (w + 2) Wall

    pad row =
      [Wall]
        ++ map decode row
        ++ replicate (w - length row + 1) Wall

printTime :: Board -> Int
printTime = foldl' step 0 . assocs
  where
    step !acc ((r, c), t) =
      acc + cost t * (1 + r + 1000 * c)

-- Local deduction

candidates :: (Position -> Tile) -> Position -> [Tile]
candidates get p = filter compatible pipes
  where
    constraints =
      [ (d, opposite d `elem` shape t)
      | (d, q) <- neighbors p,
        let t = get q,
        t /= Unknown
      ]

    compatible t =
      let ds = shape t
       in all
            ( \(d, connected) ->
                (d `elem` ds) == connected
            )
            constraints

solveBoard :: Board -> Board
solveBoard board =
  board // M.toList (go M.empty initialQueue)
  where
    initialQueue =
      Q.fromList
        [ p
        | (p, t) <- assocs board,
          t == Unknown
        ]

    get :: Map Position Tile -> Position -> Tile
    get changes p =
      M.findWithDefault (board ! p) p changes

    go !changes queue =
      case Q.viewl queue of
        EmptyL -> changes
        p :< rest
          | get changes p /= Unknown ->
              go changes rest
          | otherwise ->
              case candidates (get changes) p of
                [t] ->
                  let changes' = M.insert p t changes

                      next =
                        Q.fromList
                          [ q
                          | (_, q) <- neighbors p,
                            get changes' q == Unknown
                          ]
                   in go changes' (rest >< next)
                _ -> go changes rest

-- Graph construction

edge :: Position -> Position -> Edge
edge a b
  | a < b = (a, b)
  | otherwise = (b, a)

endpoints :: Edge -> [Position]
endpoints (a, b) = [a, b]

buildGraph :: Board -> Graph
buildGraph board = Graph vs adj (length vs)
  where
    entries = assocs board

    vs =
      [ p
      | (p, t) <- entries,
        t /= Wall
      ]

    incident p =
      [ (edge p q, q)
      | (_, q) <- neighbors p,
        board ! q /= Wall
      ]

    adj =
      array
        (bounds board)
        [ (p, if t == Wall then [] else incident p)
        | (p, t) <- entries
        ]

tileEdges :: Position -> Tile -> Edges
tileEdges p t =
  S.fromList
    [ edge p (move p d)
    | d <- shape t
    ]

initialState :: Board -> Graph -> State
initialState board graph = State req poss
  where
    known =
      [ (p, tileEdges p t)
      | p <- vertices graph,
        let t = board ! p,
        t /= Unknown
      ]

    req = S.unions (map snd known)

    allEdges =
      S.fromList
        [ e
        | p <- vertices graph,
          (e, q) <- adjacent graph ! p,
          p < q
        ]

    forbidden =
      S.fromList
        [ e
        | (p, es) <- known,
          (e, _) <- adjacent graph ! p,
          S.notMember e es
        ]

    poss = allEdges S.\\ forbidden

restore :: Board -> Edges -> Maybe Board
restore board req = do
  updates <- traverse restoreTile nonWalls
  pure (board // updates)
  where
    nonWalls =
      [ p
      | (p, t) <- assocs board,
        t /= Wall
      ]

    restoreTile p =
      case filter ((== ds) . shape) pipes of
        [t] -> Just (p, t)
        _ -> Nothing
      where
        ds =
          [ d
          | (d, q) <- neighbors p,
            S.member (edge p q) req
          ]

-- Constraint propagation

data Incident = Incident
  { mustCount :: !Int,
    mayCount :: !Int,
    undecided :: ![(Edge, Position)]
  }

classify :: State -> [(Edge, Position)] -> Incident
classify (State req poss) =
  foldl' step (Incident 0 0 [])
  where
    step (Incident must may unknown) entry@(e, _)
      | S.member e req =
          Incident (must + 1) (may + 1) unknown
      | S.member e poss =
          Incident must (may + 1) (entry : unknown)
      | otherwise =
          Incident must may unknown

propagate :: Graph -> State -> [Position] -> Maybe State
propagate graph initial seeds =
  go initial (Q.fromList seeds)
  where
    adj = adjacent graph

    go !state queue =
      case Q.viewl queue of
        EmptyL -> Just state
        p :< rest ->
          let State req poss = state

              Incident must may unknown =
                classify state (adj ! p)

              next =
                rest >< Q.fromList (map snd unknown)
           in if must > 2 || may < 2
                then
                  Nothing
                else
                  if null unknown
                    then
                      go state rest
                    else
                      if must == 2
                        then
                          let poss' =
                                foldl'
                                  (\es (e, _) -> S.delete e es)
                                  poss
                                  unknown
                           in go (State req poss') next
                        else
                          if may == 2
                            then
                              let req' =
                                    foldl'
                                      (\es (e, _) -> S.insert e es)
                                      req
                                      unknown
                               in go (State req' poss) next
                            else
                              go state rest

-- Cycle constraints

requiredNeighbors :: Graph -> Edges -> Position -> [Position]
requiredNeighbors graph req p =
  [ q
  | (e, q) <- adjacent graph ! p,
    S.member e req
  ]

walk ::
  (Position -> [Position]) ->
  Set Position ->
  Position ->
  (Position, Int, Set Position)
walk next remaining start =
  go Nothing start 0 remaining
  where
    go previous p !count !unvisited =
      let unvisited' = S.delete p unvisited
          count' = count + 1
       in case filter ((/= previous) . Just) (next p) of
            q : _
              | q /= start ->
                  go (Just p) q count' unvisited'
            _ ->
              (p, count', unvisited')

requiredAdjacency :: Graph -> Edges -> Array Position [Position]
requiredAdjacency graph req =
  fmap (map snd . filter isRequired) (adjacent graph)
  where
    isRequired (e, _) = S.member e req

preventSubcycles :: Graph -> State -> Maybe Edges
preventSubcycles graph (State req poss) = do
  let (remaining, forbidden) =
        foldl'
          inspectPath
          (active, S.empty)
          pathEnds

  checkCycles remaining

  pure forbidden
  where
    total = vertexCount graph

    adj = requiredAdjacency graph req

    next p = adj ! p

    degrees =
      [ (p, length (next p))
      | p <- vertices graph
      ]

    active =
      S.fromDistinctAscList
        [ p
        | (p, d) <- degrees,
          d > 0
        ]

    pathEnds =
      [ p
      | (p, d) <- degrees,
        d == 1
      ]

    inspectPath (!remaining, !forbidden) p
      | S.notMember p remaining =
          (remaining, forbidden)
      | otherwise =
          let (q, count, remaining') =
                walk next remaining p

              closing = edge p q

              forbidden'
                | count < total,
                  S.member closing poss,
                  S.notMember closing req =
                    S.insert closing forbidden
                | otherwise =
                    forbidden
           in (remaining', forbidden')

    checkCycles remaining
      | S.null remaining = Just ()
      | otherwise =
          let p = S.findMin remaining

              (_, count, remaining') =
                walk next remaining p
           in do
                guard (count == total)
                checkCycles remaining'

reduceState ::
  Graph ->
  Int ->
  State ->
  [Position] ->
  Maybe State
reduceState graph checkedCount state seeds = do
  propagated <- propagate graph state seeds

  let count = S.size (required propagated)

  if count == checkedCount
    then
      pure propagated
    else do
      forbidden <- preventSubcycles graph propagated

      if S.null forbidden
        then
          pure propagated
        else
          let reduced =
                propagated
                  { possible =
                      possible propagated S.\\ forbidden
                  }

              affected =
                concatMap endpoints (S.toList forbidden)
           in reduceState graph count reduced affected

-- Backtracking search

selectEdge :: Graph -> State -> Edge
selectEdge graph state =
  minimum choices
  where
    options =
      [ (length unknown, negate must, p, map fst unknown)
      | p <- vertices graph,
        let Incident must _ unknown =
              classify state (adjacent graph ! p),
        not (null unknown)
      ]

    (_, _, _, choices) =
      minimumBy
        (comparing $ \(n, m, p, _) -> (n, m, p))
        options

search :: Graph -> State -> Maybe Edges
search graph initial = do
  guard (required initial `S.isSubsetOf` possible initial)
  go (-1) initial (vertices graph)
  where
    go checkedCount current seeds = do
      state@(State req poss) <-
        reduceState graph checkedCount current seeds

      if req == poss
        then
          pure req
        else
          let e = selectEdge graph state
              nextSeeds = endpoints e
              count = S.size req

              include = State (S.insert e req) poss
              exclude = State req (S.delete e poss)
           in go count include nextSeeds
                <|> go count exclude nextSeeds

solveCircuit :: Board -> Maybe Board
solveCircuit board = do
  let graph = buildGraph board
      state = initialState board graph

  req <- search graph state
  restore board req

-- Puzzle solutions

part1 :: Board -> Int
part1 = printTime . solveBoard

part2 :: Board -> Maybe Int
part2 = fmap printTime . solveCircuit

main :: IO ()
main = do
  board <- parse <$> readFile "input.txt"

  print (part1 board)

  case part2 board of
    Just result -> print result
    Nothing -> error "No valid circuit found"
