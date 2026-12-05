module Challenges.Y2026.Day03 (solutionA, solutionB) where
import Common.Prelude (solve)
import Text.ParserCombinators.Parsec (Parser, char, (<|>))
import Control.Arrow ((>>>))
import Data.Map (Map, findWithDefault)
import Common.Coord (Coord, rightN, belowN)
import Common.Parsing (grid)
import qualified Data.Map as Map

solutionA :: String -> String
solutionA = solve parser (squares >>> length)
solutionB :: String -> String
solutionB = solve parser (id)

parser :: Parser (Map Coord Tile)
parser = Map.filter (==Tree) <$> grid tile where
    tile :: Parser Tile
    tile = do
        char '.' >> return Dirt
        <|> (char '#' >> return Tree)

squares :: Map Coord Tile -> [Bool]
squares m = concatMap (\n -> Map.elems $ Map.filter id $ Map.mapWithKey (hasSquare m n) m) ns
    where ns = [1..1000]

hasSquare :: Map Coord Tile -> Int -> Coord -> Tile -> Bool
hasSquare _ _ _ Dirt = False
hasSquare m n c Tree = 
    get (rightN n c) m == Tree
    && get (belowN n c) m == Tree
    && get (belowN n $ rightN n c) m == Tree
    where
    get :: Coord -> Map Coord Tile -> Tile
    get = findWithDefault Dirt

data Tile where
    Tree :: Tile
    Dirt :: Tile
    deriving (Show, Eq)