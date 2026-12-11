module Year2026.Day06 (solve, bfs, adjacentCorners) where
import Data.List (foldl', minimumBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Text.Read (readMaybe)

{- 
Idea: progressively search into grid

Each outer vertex has 3 edges, every inner vertex has 4

So if we remove every vertex with < 4 edges, then we're left with the next square,
whose outer vertices have < 4 edges and inner vertices have 4 edges

Continue until one vertex left
-}

solve :: String -> Either String (String, String)
solve input = do
    grid <- parseGrid input
    (x, y) <- findCoordinate grid 2026
    Right (show (findCenter grid), show x ++ "," ++ show y)

parseLine :: String -> Either String (Int, [Int])
parseLine line =
    case break (== '-') line of
        (vertex, '-' : neighbors)
            | Just vertexId <- readMaybe vertex
            , Just neighborIds <- readMaybe ("[" ++ neighbors ++ "]") ->
                Right (vertexId, neighborIds)
        _ -> Left ("Invalid input line: " ++ show line)

parseInput :: String -> Either String [(Int, [Int])]
parseInput = traverse parseLine . lines

parseGrid :: String -> Either String (Map.Map Int (Set.Set Int))
parseGrid input = do
    rows <- parseInput input
    pure (foldl' addVertex Map.empty rows)
  where
    addVertex grid (vertex, neighbors) =
        foldl' (addEdge vertex) 
            (Map.insertWith Set.union vertex Set.empty grid) 
            neighbors

    addEdge vertex grid neighbor =
        Map.insertWith Set.union neighbor (Set.singleton vertex) $
            Map.insertWith Set.union vertex (Set.singleton neighbor) grid

findCenter :: (Map.Map Int (Set.Set Int)) -> Int
findCenter m
    | Map.size m == 1 = fst (Map.findMin m) -- found center
    | otherwise       = findCenter (stripOuterLayer m) -- continue stripping

stripOuterLayer :: (Map.Map Int (Set.Set Int)) -> (Map.Map Int (Set.Set Int))
stripOuterLayer grid = Map.foldlWithKey' step grid grid
  where
    step newGrid vertex neighbors 
        -- remove border vertex from map & remove it being an edge from its neighbors
        | Set.size neighbors < 4 = 
            Set.foldl' removeFromNeighbor (Map.delete vertex newGrid) neighbors
        | otherwise = newGrid
      where
        removeFromNeighbor g neighbor = Map.adjust (Set.delete vertex) neighbor g


bfs :: Map.Map Int (Set.Set Int) -> Int -> Map.Map Int Int
bfs grid start = visit (Seq.singleton (start, 0)) (Map.singleton start 0)
  where
    visit queue distances =
        case Seq.viewl queue of
            Seq.EmptyL -> distances
            (vertex, distance) Seq.:< remaining ->
                let neighbors = Map.findWithDefault Set.empty vertex grid
                    (nextQueue, nextDistances) =
                        Set.foldl' (enqueue (distance + 1)) (remaining, distances) neighbors
                in visit nextQueue nextDistances

    enqueue distance (queue, distances) vertex
        | Map.member vertex distances = (queue, distances)
        | otherwise = (queue Seq.|> (vertex, distance), Map.insert vertex distance distances)

adjacentCorners :: Map.Map Int (Set.Set Int) -> Either String (Int, Int)
adjacentCorners grid = fst <$> adjacentCornersWithDistances grid

adjacentCornersWithDistances
    :: Map.Map Int (Set.Set Int) -> Either String ((Int, Int), Map.Map Int Int)
adjacentCornersWithDistances grid =
    case Map.keys (Map.filter ((== 2) . Set.size) grid) of
        [first, second, third, fourth] ->
            let distances = bfs grid first
                reachableCorners =
                    [(corner, distance) | corner <- [second, third, fourth],
                                          Just distance <- [Map.lookup corner distances]]
            in case reachableCorners of
                [_, _, _] ->
                    let (nearest, _) = minimumBy (comparing snd) reachableCorners
                    in Right ((first, nearest), distances)
                _ -> Left "Could not reach all four corners"
        _ -> Left "Expected four corners with two neighbors each"

findCoordinate :: Map.Map Int (Set.Set Int) -> Int -> Either String (Int, Int)
findCoordinate grid target = do
    ((_, cornerB), fromA) <- adjacentCornersWithDistances grid
    width <- distanceTo fromA cornerB
    let fromB = bfs grid cornerB
        position light = do
            distA <- distanceTo fromA light
            distB <- distanceTo fromB light
            let x = (distA - distB + width) `div` 2
            pure (x, distA - x)
    anchor1 <- position 1
    anchor2 <- position 2
    anchor3 <- position 3
    targetPosition <- position target
    let matchingPositions =
            [ orient targetPosition
            | transform <- transforms
            , let (x1, y1) = transform anchor1
                  orient point =
                      let (x, y) = transform point
                      in (x + 47 - x1, y + 30 - y1)
            , orient anchor2 == (29, 59)
            , orient anchor3 == (56, 35)
            ]
    case matchingPositions of
        [coordinate] -> Right coordinate
        [] -> Left "No grid orientation matches the three anchors"
        _ -> Left "The three anchors match more than one grid orientation"
  where
    distanceTo distances light =
        case Map.lookup light distances of
            Just distance -> Right distance
            Nothing -> Left ("Could not reach light " ++ show light)

    transforms =
        [ flipX . flipY . swapAxes
        | flipX <- [id, \(x, y) -> (-x, y)]
        , flipY <- [id, \(x, y) -> (x, -y)]
        , swapAxes <- [id, \(x, y) -> (y, x)]
        ]

