module Year2026.Day03 (solve) where
import qualified Data.Set as Set

type Coord = (Int, Int)

solve :: String -> Either String (String, String)
solve input =
    let forest = lines input
        trees  = treePositions forest
        rows = length forest
        cols = case forest of
            [] -> 0
            firstRow : _ -> length firstRow
        treeSet = Set.fromList trees
    in Right (show (countAllSquares treeSet rows cols), show (countAllRotatedSquares treeSet))

-- Get indices for every tree in the grid (row, col), ordered from top-left to bottom-right
treePositions :: [String] -> [Coord]
treePositions forest =
    [ (row, column)
    | (row, cells) <- zip [0..] forest -- attaches index to each row
    , (column, cell) <- zip [0..] cells -- attaches index to each column
    , cell == '#'
    ]

-- Counts all squares in forest
countAllSquares :: Set.Set Coord -> Int -> Int -> Int
countAllSquares treeSet rows cols = sum [countTreeSquares coord treeSet rows cols | coord <- Set.toList treeSet]

-- Counts all squares that this tree is the top-left corner of
countTreeSquares :: Coord -> Set.Set Coord -> Int -> Int -> Int
countTreeSquares (row, col) treeSet rows cols = 
    let maxLength = min (rows - 1 - row) (cols - 1 - col)
    in length [d | d <- [1..maxLength], isSquare (row, col) d treeSet]

-- given a tree coordinate, square side length, and list of all trees, 
-- return True if the tree forms the top-left corner of a square
isSquare :: Coord -> Int -> Set.Set Coord -> Bool
isSquare (row, col) d treeSet = all (`Set.member` treeSet) [(row+d, col), (row, col+d), (row+d, col+d)]

-- Treat current element as top corner (or top-left) of all possible squares
-- Every possible square can be found by finding the "bottom left" corner in the region below and left of the top corner
-- Any time we find a tree in that region, we can derive the coordinates of the other two corners and check
countAllRotatedSquares :: Set.Set Coord -> Int
countAllRotatedSquares treeSet = 
    length
        [ ()
        | (topRow, topCol) <- Set.toList treeSet
        , (leftRow, leftCol) <- Set.toList treeSet
        , leftRow > topRow
        , leftCol <= topCol
        , let rowDelta = topRow - leftRow
              colDelta = topCol - leftCol
        , Set.member (leftRow - colDelta, leftCol + rowDelta) treeSet
        , Set.member (topRow - colDelta, topCol + rowDelta) treeSet
        ]
