module Challenges.Y2025.Day05 (solutionA, solutionB) where
import Common.Prelude (solve)
import Common.Parsing (int)
import Text.ParserCombinators.Parsec (Parser, many1, newline, char, sepEndBy1)
import Control.Arrow ((>>>), Arrow (first))
import Common.Interval (Interval (..), isIn)
import qualified Common.Interval as Interval

solutionA :: String -> String
solutionA = solve parser (first Interval.simplify >>> uncurry anyIn >>> length)
solutionB :: String -> String
solutionB = solve parser (fst >>> Interval.simplify >>> map iLen >>> sum)

anyIn :: [Interval Int] -> [Int] -> [Int]
anyIn is = filter (`p` is) where
    p :: Int -> [Interval Int] -> Bool
    p n = any (n `isIn`)

iLen :: Interval Int -> Int
iLen (Interval l u) = u - l + 1
iLen Empty = 0

parser :: Parser ([Interval Int], [Int])
parser = do
    is <- many1 interval
    _ <- newline
    ns <- sepEndBy1 int newline
    return (is, ns)
    where
        interval :: Parser (Interval Int)
        interval = do
            lb <- int
            _ <- char '-'
            ub <- int
            _ <- newline
            return $ Interval.fromPair (lb,ub)