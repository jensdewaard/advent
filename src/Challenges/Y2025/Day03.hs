module Challenges.Y2025.Day03 (solutionA, solutionB, maximumJoltage) where
import Common.Prelude (solve)
import Text.ParserCombinators.Parsec (Parser, newline, sepEndBy1, many1, digit)
import Data.List (elemIndex)
import Data.Char (digitToInt)
import Data.Maybe (fromJust)
import Control.Arrow ((>>>))

solutionA :: String -> String
solutionA = solve parser (map (maximumJoltage 2 . map digitToInt ) >>> sum)
--solutionA = solve parser id
solutionB :: String -> String
solutionB = solve parser (map (maximumJoltage 12 . map digitToInt) >>> sum)

parser :: Parser [String]
parser = bank `sepEndBy1` newline where
        bank = many1 digit

maximumJoltage :: Int -> [Int] -> Int
maximumJoltage _ [] = 0
maximumJoltage 0 _ = 0
maximumJoltage size ns = let
        l = length ns
        m = maximum (take (l - size + 1) ns)
        i = fromJust $ elemIndex m ns
        in m*10^(size - 1) + maximumJoltage (size - 1) (drop (succ i) ns)

