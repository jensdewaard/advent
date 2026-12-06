module Challenges.Y2026.Day06 (solutionA, solutionB) where
import Common.Prelude (solve)
import Text.ParserCombinators.Parsec (Parser, newline, sepEndBy1, sepBy, char)
import Data.Graph.Inductive (Gr, Graph (mkGraph), Node, level, nodes, deg, lab)
import Common.Parsing (int)
import Data.List (sort, nub, minimumBy, find)
import qualified Data.Map as Map
import Data.Ord (comparing)
import Common.Coord (Coord)
import Data.Map (Map)
import Data.Maybe (fromJust)

solutionA :: String -> String
solutionA = solve parser center
solutionB :: String -> String
solutionB = solve parser answer

answer :: Gr Int () -> Coord
answer g = let
    placed = placeGrid g
    (l1, t1) = head requirements
    in case findCorrectMapping placed requirements of
        Just m -> let tr = t1 - m (placed Map.! l1)
                  in m (placed Map.! 2026) + tr
        Nothing -> (0, 0)

requirements :: [(Int, Coord)]
requirements = [
    (1, (47,30)),
    (2, (29,59)),
    (3, (56,35))
    ]

findCorrectMapping :: Map Int Coord -> [(Int, Coord)] -> Maybe (Coord -> Coord)
findCorrectMapping cs rs = find fits dihedrals
    where
        fits m = all mp rs where
            mp (x,t) = Map.map m cs Map.! x == t - tr
            tr = t1 - m (cs Map.! l1)
            (l1, t1) = head rs

placeGrid :: Gr Int () -> Map Int Coord
placeGrid g = let
    c = head (corners g)
    dc = Map.fromList (level c g)
    c1 = minimumBy (comparing (dc Map.!)) [ x | x <- corners g, x /= c ]
    ns = nodes g
    dc1 = Map.fromList (level c1 g)
    coord :: Node -> Coord
    coord n = let
        d :: Int
        d = dc Map.! n
        y :: Int
        y  = (d + (dc1 Map.! n) - (dc Map.! c1)) `div` 2
        in (d - y, y)
    in Map.fromList $ map (\n -> (fromJust $ lab g n, coord n)) ns

-- Center node of a graph is the node with the minimum eccentricity
center :: Gr Int () -> Node
center g = fst (minimumBy (comparing snd) [ (n, eccentricity g n) | n <- nodes g])

-- Eccentricity of a node n is maximum distance between n and any other node m
eccentricity :: Gr Int () -> Node -> Int
eccentricity g n = maximum (map snd (level n g))

corners :: Gr Int () -> [Node]
corners g = [n | n <- nodes g, deg g n == 4]

dihedrals :: [Coord -> Coord]
dihedrals = [
    id,
    \(x,y) -> (-y, x),
    \(x,y) -> (-x, -y),
    \(x,y) -> (y, -x),
    \(x,y) -> (x, -y),
    \(x,y) -> (-x, y),
    \(x,y) -> (y,x),
    \(x,y) -> (-y, -x)
    ]

parser :: Parser (Gr Int ())
parser = mkLightGraph <$> line `sepEndBy1` newline
  where
    line = do
      n1 <- int
      _  <- char '-'
      os <- int `sepBy` char ','
      return (n1, os)

mkLightGraph :: [(Int, [Int])] -> Gr Int ()
mkLightGraph ls = mkGraph lnodes ledges
  where
    ids    = sort (nub (map fst ls ++ concatMap snd ls))
    idx    = Map.fromList (zip ids [1..])
    lnodes = [ (idx Map.! lightId, lightId) | lightId <- ids ]
    fwd    = [ (idx Map.! a, idx Map.! b, ()) | (a, bs) <- ls, b <- bs ]
    ledges = fwd ++ [ (t, f, ()) | (f, t, _) <- fwd ]