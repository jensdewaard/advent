module Challenges.Y2026.Day05 (solutionA, solutionB) where
import Common.Prelude (solve)
import Data.Char (digitToInt)
import Text.ParserCombinators.Parsec (Parser, space, sepBy, string, (<|>), try, char, digit)
import Control.Arrow ((>>>), (&&&))
import Common.Int (toInt, digits)
import Numeric (showOct)

solutionA :: String -> String
solutionA = solve parser (id)
solutionB :: String -> String
solutionB = solve parser (const "")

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

apply :: Display -> Button -> Display
apply (Display _ d2 d3 d4) (Append n)
    = Display d2 d3 d4 n
apply (Display d1 d2 d3 _) Backspace
    = Display 0 d1 d2 d3
apply (Display d1 d2 d3 d4) (Replace x y)
    = Display
        (if d1 == x then y else d1)
        (if d2 == x then y else d2)
        (if d3 == x then y else d3)
        (if d4 == x then y else d4)
apply (Display d1 d2 d3 d4) (Multiply n) = 
    Display e1 e2 e3 e4 where
        [_,e1,e2,e3,e4] = digits m
        m = n * toInt [d1,d2,d3,d4]
apply (Display d1 d2 d3 d4) (Divide n) =
    Display e1 e2 e3 e4 where
        [_,e1,e2,e3,e4] = digits m
        m = toInt [d1, d2, d3, d4] `div` n
apply (Display d1 d2 d3 d4) Octal = 
    Display e1 e2 e3 e4 where
        [_, e1, e2, e3,e4 ] = digits m
        m = showOct $ toInt [d1,d2,d3,d4]


parser :: Parser [Button]
parser = button `sepBy` space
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
