module Year2026.Day04 (solve) where
import Data.List.Split (chunksOf)
import Data.Maybe (isJust)
import Control.Monad (foldM)
import Data.List (find)

solve :: String -> Either String (String, String)
solve input = do
    let barcodes = lines input
    lengths <- maybe (Left "A barcode has no matching sequence") Right
                     (traverse shortestPatternLength barcodes)
    singleLength <- maybe (Left "A barcode has no matching sequence") Right
                    (shortestPatternLength (concat barcodes))                
    Right (show (sum lengths), show singleLength)

-- Strategy: attempt to find barcode pattern starting with length 1 up to length of entire barcode
shortestPatternLength :: String -> Maybe Int
shortestPatternLength barcode = find (hasPatternOfLength barcode) [1 .. (length barcode)]

-- Return True if a valid barcode pattern can be made with len length
-- Strategy: initialize the pattern as all "?"'s, and progressively replace with characters required 
-- for the pattern after reading each chunk of the barcode. If we have a mismatch (i.e. two different 
-- characters needed in the same position), then we know we cannot construct a pattern with this length
hasPatternOfLength :: String -> Int -> Bool
hasPatternOfLength barcode len =
    let pat = replicate len '?'
        chunks = chunksOf len barcode
    in isJust (foldM mergeChunk pat chunks)

-- Returns the updated barcode pattern after learning from this chunk of the barcode
-- If the barcode has a "?", the pattern is valid at that position
-- If the barcode has a character and the pattern is "?" at that position, replace with the character
-- If we detect a mismatch between the pattern and chunk, return Nothing
mergeChunk :: String -> String -> Maybe String
mergeChunk pat chunk =
    let (prefix, suffix) = splitAt (length chunk) pat -- split into prefix/suffix for possibly truncated chunk at the end
    in (++ suffix) <$> traverse mergeChar (zip prefix chunk)
    where
        mergeChar (patCh, chunkCh)
            | chunkCh == '?' || chunkCh == patCh = Just patCh
            | patCh == '?'                       = Just chunkCh
            | otherwise                          = Nothing

