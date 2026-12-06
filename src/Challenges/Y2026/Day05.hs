module Challenges.Y2026.Day05 (solutionA, solutionB) where
import Common.Prelude (solve)
import Data.Char (digitToInt)
import Data.List.Extra (takeEnd)
import Text.ParserCombinators.Parsec (Parser, space, sepBy, string, (<|>), try, char, digit, sepEndBy)
import Control.Arrow ((>>>), (&&&))
import Common.Int (toInt, digits, digitsBase, octal)
import Numeric (showOct)
import Common.Search (dfsUntil, dfs)
import Data.List (nub)

solutionA :: String -> String
solutionA = solve parser ((\bs -> dfs (search bs) start) >>> map (value . fst) >>> nub >>> sum)
solutionB :: String -> String
solutionB = solve parser ((\bs -> dfs (search' bs) (map fst start)) >>> map value >>> nub >>> sum)

search :: [Button] -> (Display, Int) -> [(Display, Int)]
search _ (_, n)
    | n >= 3 = []
search bs (d,n) = map ((,n+1) . apply d) bs

search' :: [Button] -> Display -> [Display]
search' bs d = map (apply d) bs

start :: [(Display, Int)]
start = [(Display 0 0 0 0, 0)]

data Button where
    Append :: Int -> Button
    Multiply :: Int -> Button
    Divide :: Int -> Button
    Replace :: Int -> Int -> Button
    Octal :: Button
    Backspace :: Button
    deriving (Show, Eq)

data Display where
    Display :: Int -> Int -> Int -> Int -> Display
    deriving (Show, Eq, Ord)

press :: Button -> Int -> Int
press (Append n) v    = 10 * v + n
press (Multiply n) v  = v * n
press (Divide n) v    = v `div` n
press (Replace x y) v = toInt (map (\c -> if c == x then y else c) (digits v))
press Octal v         = octal v
press Backspace v     = v `div` 10

apply :: Display -> Button -> Display
apply d b = if v' > 9999 then d else mkDisplay v'
  where v' = press b (value d)

mkDisplay :: Int -> Display
mkDisplay v = case padded of
    [a, b, c, d] -> Display a b c d
    _            -> Display 0 0 0 0
  where
    ds     = digits v
    padded = replicate (4 - length ds) 0 ++ ds

value :: Display -> Int
value (Display a b c d) = toInt [a, b, c, d]

parser :: Parser [Button]
parser = button `sepEndBy` space
    where
        button :: Parser Button
        button = do
            try (string "[oct]" >> return Octal)
            <|> try (string "[bksp]" >> return Backspace)
            <|> try (do
                _ <- char '['
                f <- digitToInt <$> digit
                _ <- string "->"
                r <- digitToInt <$> digit
                _ <- char ']'
                return (Replace f r)
                )
            <|> try (do
                _ <- char '['
                _ <- char '*'
                n <- digitToInt <$> digit
                _ <- char ']'
                return (Multiply n)
            )
            <|> try (do
                _ <- char '['
                _ <- char '/'
                n <- digitToInt <$> digit
                _ <- char ']'
                return (Divide n)
            )
            <|> try (do
                _ <- char '['
                n <- digitToInt <$> digit
                _ <- char ']'
                return (Append n)
                )
