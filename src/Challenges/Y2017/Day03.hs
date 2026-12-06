module Challenges.Y2017.Day03 (solutionA, solutionB) where
import Common.Prelude
import Text.ParserCombinators.Parsec
import Common.Parsing (int)
import Control.Arrow ((>>>))
import Common.Coord
import Data.Map (Map)
import Data.Maybe (fromMaybe, fromJust)
import Data.Monoid (First (..), Sum (..))
import qualified Data.Map as Map

solutionA :: String -> String
solutionA = solve parser (pred >>> (day3Gen !!) >>> dist origin)

solutionB :: String -> String
solutionB = solve parser ((,values) >>> firstAbove >>> fromJust)

firstAbove :: (Int, [Int]) -> Maybe Int
firstAbove (n, vs) = getFirst
       (foldMap (\v -> First (if v > n then Just v else Nothing)) vs)


parser :: Parser Int
parser = int

directions :: [Coord -> Coord]
directions = [ move R, move U, move L, move D ]

day3Gen :: [Coord]
day3Gen = scanl (\c f -> f c) origin $ concat $ zipWith replicate steps (cycle directions)
    where
        steps = concat $ zipWith (\a b -> [a,b]) [1..] [1..]

values :: [Int]
values = map snd (scanl step (Map.singleton origin 1, 1) (tail day3Gen))
    where
        step (m, _) c = let v = neighborSum m c in (Map.insert c v m, v)

neighborSum :: Map Coord Int -> Coord -> Int
neighborSum m c = getSum (foldMap (\d -> Sum (fromMaybe 0 (Map.lookup d m))) (cardinal c ++ diag c))
