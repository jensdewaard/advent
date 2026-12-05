module Challenges.Y2026.Day03 (solutionA, solutionB) where
import Common.Prelude (solve)
import Text.ParserCombinators.Parsec (Parser, char, (<|>))
import Control.Arrow ((>>>))
import Common.Coord (Coord)
import Common.Parsing (grid)
import qualified Data.Map as Map
import Data.Set (Set, member)
import qualified Data.Set as Set

solutionA :: String -> String
solutionA = solve parser (countSquares axisAligned)
solutionB :: String -> String
solutionB = solve parser (countSquares anyOrientation)

parser :: Parser (Set Coord)
parser = (Set.fromList <$> Map.keys) . Map.filter (==Tree) <$> grid tile where
    tile :: Parser Tile
    tile = do
        char '.' >> return Dirt
        <|> (char '#' >> return Tree)

squares :: Set Coord -> [Coord] -> Set (Coord, Coord)
squares trees us = Set.fromList
    [ (c, u)
    | c <- Set.toList trees
    , u <- us
    , member (c + u) trees
    , member (c + rot u) trees
    , member (c + u + rot u) trees
    ]
    where rot (a, b) = (-b, a)

countSquares :: (Int -> [Coord]) -> Set Coord -> Int
countSquares vs ts = Set.size (squares ts (vs bound))
    where bound = max (maximum (Set.map fst ts)) (maximum (Set.map snd ts))

axisAligned :: Int -> [Coord]
axisAligned bound = [(n, 0) | n <- [1..bound]]

anyOrientation :: Int -> [Coord]
anyOrientation bound = [(a, b) | a <- [1..bound], b <- [0..bound - a]]

data Tile where
    Tree :: Tile
    Dirt :: Tile
    deriving (Show, Eq)