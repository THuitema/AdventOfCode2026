module Year2026.Day02 (solve) where
import Data.List (elemIndex, find)
import qualified Data.Map.Strict as Map

colorOrder :: String
colorOrder = "roygbv"

cycleLength :: Int
cycleLength = length colorOrder

solve :: String -> Either String (String, String)
solve input = do
    program <- case lines input of
        [line] -> Right line
        _      -> Left "Expected exactly one line"
    waypoints <- traverse decodeColor program
    pure (show (totalDistance waypoints), show (rearrangedDistance waypoints))

decodeColor :: Char -> Either String Int
decodeColor color = maybe (Left ("Unknown color")) Right (elemIndex color colorOrder)

totalDistance :: [Int] -> Int
totalDistance [] = 0
totalDistance [a] = distance 0 a
totalDistance (a:b:xs) = (distance a b) + (totalDistance (b:xs))

distance :: Int -> Int -> Int
distance p1 p2 = case compare p1 p2 of
    LT -> p2 - p1
    EQ -> cycleLength
    GT -> (p2 - p1) `mod` cycleLength

rearrangedDistance :: [Int] -> Int
rearrangedDistance waypoints = 
    let counts = countColors waypoints
    in rearrangeStep counts 0

-- Find the color furthest from the starting color and rearrange program to put all of that color next
rearrangeStep :: Map.Map Int Int -> Int -> Int
rearrangeStep counts startPos =
    case furthestColor counts startPos of
        Nothing -> 0
        Just (nextPos, count) -> 
            let stepDistance = distance startPos nextPos + (count - 1) * cycleLength -- travel from startPos to p, then travel to each successive p
                restDistance = rearrangeStep (Map.delete nextPos counts) nextPos
            in stepDistance + restDistance
        
-- Returns color furthest from starting color and number of instances of that color
furthestColor :: Map.Map Int Int -> Int -> Maybe (Int, Int)
furthestColor counts startPos = 
    find (\(_, count) -> count /= 0) candidates
    where
        candidates = 
            [ (pos, Map.findWithDefault 0 pos counts)
            | offset <- [0..(cycleLength - 1)]
            , let pos = (startPos - offset) `mod` cycleLength
            ]

-- Builds frequency map for each color
countColors :: [Int] -> Map.Map Int Int -- (color position, count)
countColors ps = Map.fromListWith (+) [(pos, 1) | pos <- ps]

