module Challenges.Y2025.Day02 (solutionA, solutionB, valid) where
import Common.Prelude (solve)
import Common.Parsing (int)
import Common.List (chunksOf, allEqual)
import Text.ParserCombinators.Parsec (Parser, char, sepEndBy1)
import Control.Arrow ((>>>))

solutionA :: String -> String
solutionA = solve parser (map (filter (not . validN 2)) >>> map sum >>> sum)
solutionB :: String -> String
solutionB = solve parser (map (filter (not . valid)) >>> map sum >>> sum)

valid :: Int -> Bool
valid n = let 
        l = length (show n)
        in all (`validN` n) [2..l]

validN :: Int -> Int -> Bool
validN k n = let
        sn = show n
        l = max (length sn `div` k) 1
        cs = chunksOf l sn
        in not $ allEqual cs

parser :: Parser [[Int]]
parser = ns `sepEndBy1` char ',' where
        ns = do
                l <- int
                _ <- char '-'
                h <- int
                return [l .. h]
