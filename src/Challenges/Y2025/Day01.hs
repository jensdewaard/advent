module Challenges.Y2025.Day01 (solutionA, solutionB, clicks) where
import Common.Prelude (solve)
import Common.Parsing (int)
import Control.Arrow ((>>>))
import Text.ParserCombinators.Parsec (Parser, char, sepEndBy1, newline, (<|>))

solutionA :: String -> String
solutionA = solve parser (foldl rot (0,50) >>> fst)
solutionB :: String -> String
solutionB = solve parser (foldl rot2 (0,50) >>> fst)
-- 6189 too low
-- 6312 too high

rot :: (Int, Int) -> Int -> (Int, Int)
rot (a,b) n = (a + x, y) where 
        y = (b + n) `mod` 100
        x = if y == 0 then 1 else 0

rot2 :: (Int, Int) -> Int -> (Int, Int)
rot2 (a,b) n = (a + x, y) where
        x = clicks b n
        y = (b + n) `mod` 100

clicks :: Int -> Int -> Int
clicks b n
        | n > 0 && (b + n) `mod` 100 == 0 = (b + n) `div` 100 - 1
        | n > 0                           = (b + n) `div` 100
        | n < 0 && b == 0 && (b + n) `mod` 100 /= 0 = abs ((b + n) `div` 100) - 1
        | n < 0 && (b + n) == 0           = (b + n) `div` 100
        | n < 0 && (b + n) `mod` 100 == 0 = abs $ (b + n) `div` 100
        | n < 0                           = abs $ (b + n) `div` 100
        | otherwise = 0

parser :: Parser [Int]
parser = let
        lf = do 
                _ <- char 'L' 
                i <- int
                return $ (-1) * i
        rg = char 'R' >> int
        in (lf <|> rg) `sepEndBy1` newline
