module Challenges.Y2025.Day03 (solutionA, solutionB, maximumJoltage) where
import Common.Prelude (solve)
import Common.Parsing (int)
import Text.ParserCombinators.Parsec (Parser, newline, sepEndBy1, many1, digit)
import Data.List (elemIndex)
import Data.Char (digitToInt)
import Data.Maybe (fromJust)
import Common.Int (digits)
import Control.Arrow ((>>>), (&&&))

solutionA :: String -> String
solutionA = solve parser (map (maximumJoltage . map digitToInt ) >>> sum)
--solutionA = solve parser id
solutionB :: String -> String
solutionB = solve parser (const "")

parser :: Parser [String]
parser = bank `sepEndBy1` newline where
        bank = many1 digit

maximumJoltage :: [Int] -> Int
maximumJoltage [] = 0
maximumJoltage ns = let
        m = maximum (init ns)
        i = fromJust $ elemIndex m ns
        in m * 10 + maximum (drop (i+1) ns)
