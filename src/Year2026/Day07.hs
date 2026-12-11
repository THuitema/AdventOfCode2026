module Year2026.Day07 (solve) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Char (isDigit)
import Data.Ratio (denominator, numerator)
import Text.ParserCombinators.ReadP
    (ReadP, char, eof, munch1, readP_to_S, skipSpaces, string, satisfy)
import Control.Applicative ((<|>))
import Control.Monad (foldM)

{-
Strategy:

Since there are apparently many unnecessary instructions for finding the shovel,
lets parse everything first, then essentially do DFS into what the shovel requires

e.g. if it is between two locations, do recursive calls on them to find their locations first

This way, we only calculate the coordinates of what is actually required to know the shovel's
-}

data Instruction
    = At (Int, Int)
    | From (Int, Int) String
    | Between String String

type InstructionIndex = Map.Map String [Instruction]

solve :: String -> Either String (String, String)
solve input = do
    instructions <- parseInstructions input
    shovelCoords <- evaluate "SHOVEL" instructions 
    xCoords      <- solveCoordinate "X" instructions
    Right (show shovelCoords, show xCoords)

-- Try the key's own instructions, or work backward from Between references.
evaluate :: String -> InstructionIndex -> Either String (Int, Int)
evaluate = evaluateWithPath Set.empty

evaluateWithPath :: Set.Set String -> String -> InstructionIndex -> Either String (Int, Int)
evaluateWithPath active key instructions
    | Set.member key active = Left ("Circular dependency while evaluating " ++ key)
    | otherwise =
        case Map.lookup key instructions of
            Just entries -> try entries
            Nothing      -> tryRefs candidates
  where
    recurse reference = evaluateWithPath (Set.insert key active) reference instructions

    candidates =
        [ (midpoint, if left == key then right else left)
        | (midpoint, entries) <- Map.toList (findBetweenReferences key instructions)
        , Between left right <- entries
        ]

    try [] = Left ("No instructions")
    try [instruction] = evaluateInstruction instruction
    try (instruction : rest) = case evaluateInstruction instruction of
        Right position -> Right position
        Left _         -> try rest

    evaluateInstruction (At position) = Right position
    evaluateInstruction (From (x,y) k) = do
        (kX, kY) <- recurse k
        Right (kX + x, kY + y)
    evaluateInstruction (Between k1 k2) = do
        (k1X, k1Y) <- recurse k1
        (k2X, k2Y) <- recurse k2
        Right ((k1X + k2X) `div` 2, (k1Y + k2Y) `div` 2)

    tryRefs [] = Left ("No instruction or Between references for " ++ key)
    tryRefs [(midpoint, other)] = evaluateBetweenRef midpoint other
    tryRefs ((midpoint, other) : rest) =
        case evaluateBetweenRef midpoint other of
            Right position -> Right position
            Left _         -> tryRefs rest

    evaluateBetweenRef midpoint other = do
        (midpointX, midpointY) <- recurse midpoint
        (otherX, otherY)       <- recurse other
        Right (2 * midpointX - otherX, 2 * midpointY - otherY)

findBetweenReferences :: String -> InstructionIndex -> InstructionIndex
findBetweenReferences target = Map.mapMaybe matchingInstructions
  where
    matchingInstructions instructions =
        case filter mentionsTarget instructions of
            []      -> Nothing
            matches -> Just matches

    mentionsTarget (Between left right) =
        target == left || target == right
    mentionsTarget _ = False

type Equation = (Map.Map String Rational, (Rational, Rational))

solveCoordinate :: String -> InstructionIndex -> Either String (Integer, Integer)
solveCoordinate target instructions = do
    pivots <- foldM addEquation Map.empty
        [ toEquation key instruction
        | (key, entries) <- Map.toList instructions
        , instruction <- entries
        ]
    case Map.lookup target pivots of
        Just (_, (x, y))
            | denominator x == 1 && denominator y == 1 ->
                Right (numerator x, numerator y)
            | otherwise -> Left ("Non-integer coordinates for " ++ target)
        Nothing -> Left ("Insufficient instructions to determine " ++ target)
  where
    addEquation pivots (coefficients, (x, y)) =
        -- Leave the target until last so its pivot row isolates it.
        case Map.lookupMin (Map.delete target coefficients)
             <|> ((,) target <$> Map.lookup target coefficients) of
            Nothing
                | x == 0 && y == 0 -> Right pivots
                | otherwise        -> Left "Inconsistent coordinate instructions"
            Just (key, coefficient) ->
                case Map.lookup key pivots of
                    Nothing -> Right (Map.insert key
                        (Map.map (/ coefficient) coefficients, (x / coefficient, y / coefficient))
                        pivots)
                    Just (terms, (pivotX, pivotY)) ->
                        let remaining = Map.filter (/= 0) $
                                Map.unionWith (+) coefficients (Map.map (* negate coefficient) terms)
                        in addEquation pivots
                            (remaining, (x - coefficient * pivotX, y - coefficient * pivotY))

toEquation :: String -> Instruction -> Equation
toEquation key (At (x, y)) = (Map.singleton key 1, (fromIntegral x, fromIntegral y))
toEquation key (From (x, y) reference) =
    (Map.filter (/= 0) (Map.fromListWith (+) [(key, 1), (reference, -1)]),
     (fromIntegral x, fromIntegral y))
toEquation key (Between left right) =
    (Map.filter (/= 0) (Map.fromListWith (+) [(key, 2), (left, -1), (right, -1)]), (0, 0))

parseInstructions :: String -> Either String InstructionIndex
parseInstructions input =
    (foldr (\(key, instruction) index -> Map.insertWith (++) key [instruction] index) Map.empty) <$> traverse runLine (lines input)
  where
    runLine line =
        case readP_to_S (parseLine <* skipSpaces <* eof) line of
            [(entry, "")] -> Right entry
            [] -> Left ("Invalid instruction")
            _  -> Left ("Ambiguous instruction")

parseLine :: ReadP (String, Instruction)
parseLine = do
    key <- parseKey
    _ <- string " is "
    instruction <- parseInstruction
    pure (key, instruction)

parseInstruction :: ReadP Instruction
parseInstruction = 
        (At <$> (string "at " *> ((,) <$> number <*> (char ',' *> number))))
    <|> (From 
          <$> ((,) <$> parseSignedInt <*> (char ',' *> parseSignedInt)) 
          <*> (string " from " *> parseKey))
    <|> (Between <$> (string "between " *> parseKey) <*> (string " and " *> parseKey))

parseKey :: ReadP String
parseKey = munch1 (\c -> c >= 'A' && c <= 'Z')

number :: ReadP Int
number = read <$> munch1 isDigit

parseSignedInt :: ReadP Int
parseSignedInt = do
    sign <- satisfy (`elem` "+-")
    n <- number
    pure (if sign == '-' then negate n else n)
