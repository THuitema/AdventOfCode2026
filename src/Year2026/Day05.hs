module Year2026.Day05 (solve) where

import Control.Applicative ((<|>))
import Data.Char (digitToInt, isDigit)
import qualified Data.Set as Set
import Text.ParserCombinators.ReadP
    (ReadP, between, char, eof, many, munch1, readP_to_S, skipSpaces, string)

data Expression
    = Append Int
    | Multiply Int
    | Divide Int
    | Replace Int Int
    | Oct
    | Bksp
    deriving (Eq, Show)

solve :: String -> Either String (String, String)
solve input = do
    exprs <- parseExpressions input
    Right (show (sumReachable exprs 3), show (sumReachableDigitLimit exprs 4))

parseExpressions :: String -> Either String [Expression]
parseExpressions input =
    case readP_to_S (skipSpaces *> many (expressionP <* skipSpaces) <* eof) input of
        [(expressions, "")] -> Right expressions
        _                   -> Left "Invalid command list"

expressionP :: ReadP Expression
expressionP = between (char '[') (char ']') body
  where
    body =
        (Append <$> number)
            <|> (Multiply <$> (char '*' *> number))
            <|> (Divide <$> (char '/' *> number))
            <|> (Replace <$> number <*> (string "->" *> number))
            <|> (Oct <$ string "oct")
            <|> (Bksp <$ string "bksp")

number :: ReadP Int
number = read <$> munch1 isDigit

sumReachable :: [Expression] -> Int -> Int
sumReachable exprs pressesLeft = sum (reachable pressesLeft 0)
  where
    reachable 0 val = Set.singleton val
    reachable n val =
        Set.insert val $
            Set.unions
                [ reachable (n - 1) (calculate val expr)
                | expr <- exprs
                ]

sumReachableDigitLimit :: [Expression] -> Int -> Int
sumReachableDigitLimit exprs digitLimit = sum (reachable Set.empty 0)
  where
    limit = 10 ^ digitLimit
    reachable seen val = foldl' (visit val) (Set.insert val seen) exprs
    visit val seen expr
        | result < 0 || result >= limit = seen
        | Set.member result seen = seen
        | otherwise = reachable seen result
      where
        result = calculate val expr

calculate :: Int -> Expression -> Int
calculate val expr = case expr of
    Append x -> val * 10 + x
    Multiply x -> val * x
    Divide x -> val `div` x
    Replace x y -> replace val x y
    Oct -> octal val
    Bksp -> val `div` 10

replace :: Int -> Int -> Int -> Int
replace val x y = foldl' step 0 (show val)
  where
    step acc c =
        let digit = digitToInt c
        in acc * 10 + (if digit == x then y else digit)

octal :: Int -> Int
octal 0 = 0
octal n = n `mod` 8 + 10 * octal (n `div` 8)
