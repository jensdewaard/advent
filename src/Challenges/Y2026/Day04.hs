module Challenges.Y2026.Day04 (solutionA, solutionB) where
import Common.Prelude (solve)
import Text.ParserCombinators.Parsec (Parser, newline, sepEndBy1, letter, many1, (<|>), char)
import Control.Arrow ((>>>))
import Data.Maybe (listToMaybe, fromJust)
import Common.List (allEqual)

solutionA :: String -> String
solutionA = solve parser (map minimumPeriod >>> sum)
solutionB :: String -> String
solutionB = solve parser (foldMap id >>> minimumPeriod)

parser :: Parser [Barcode]
parser = many1 (letter <|> char '?') `sepEndBy1` newline

type Barcode = [Char]

minimumPeriod :: Barcode -> Int
minimumPeriod b = fromJust $ listToMaybe [p | p <- [1..n], isPeriod p b]
    where n = length b

isPeriod :: Int -> Barcode -> Bool
isPeriod p b = all (allEqual . filter (/= '?')) (residueClasses p b)

residueClasses :: Int -> String -> [[Char]]
residueClasses p b = [
    [ c | (i, c) <- zip [0..] b, i `mod` p == r ]
    | r <- [0..p-1]
    ]