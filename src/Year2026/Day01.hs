module Year2026.Day01 (solve) where
import Data.List (sortOn)
import Data.Ord (Down(..))
import Text.Read (readMaybe)
import qualified Data.Map.Strict as Map
 
solve :: String -> Either String (String, String)
solve input =
    case traverse readMaybe (lines input) of
        Nothing -> Left "Input failed to parse"
        Just nums ->
            let counts     = countIds nums
                top3Ids    = map fst $ take 3 $ sortOn (Down . snd) counts
                bottom3Ids = map fst $ take 3 $ sortOn snd counts
            in  Right (show (product top3Ids), show (product bottom3Ids))

countIds :: [Int] -> [(Int, Int)] -- (ID, count)
countIds nums = Map.toList $ foldl' (\m n -> Map.insertWith (+) n 1 m) Map.empty nums

