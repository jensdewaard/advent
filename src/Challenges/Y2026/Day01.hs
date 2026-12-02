module Challenges.Y2026.Day01 (solutionA, solutionB) where
import Common.Prelude (solve)
import Common.Parsing (int)
import Common.List (occur)
import Control.Arrow ((>>>))
import Data.List (sortBy)
import Text.ParserCombinators.Parsec (Parser, sepEndBy1, newline)
import Data.Ord (comparing)

solutionA :: String -> String
solutionA = solve parser (occur >>> sortBy (comparing snd) >>> reverse >>> take 3 >>> map fst >>> product)
solutionB :: String -> String
solutionB = solve parser (occur >>> sortBy (comparing snd) >>> take 3 >>> map fst >>> product)

parser :: Parser [Int]
parser = int `sepEndBy1` newline