
module Challenges.Y2026.Day02 (solutionA, solutionB) where
import Common.Prelude (solve)
import Text.ParserCombinators.Parsec (Parser, many1, letter)
import Control.Arrow ((>>>), Arrow (first))
import Data.Tuple (fst)
import Data.List (sort)

solutionA :: String -> String
solutionA = solve parser (map wp >>> foldl step (0, R))
solutionB :: String -> String
solutionB = solve parser (map wp >>> sort >>> foldl step (0,R))

parser :: Parser [Char]
parser = many1 letter

wp :: Char -> Waypoint
wp 'r' = R
wp 'o' = O
wp 'y' = Y
wp 'g' = G
wp 'b' = B
wp 'v' = V
wp _ = error "no such waypoint"

step :: (Int, Waypoint) -> Waypoint -> (Int, Waypoint)
step (n, c1) c2 = (n + diff c1 c2, c2)

data Waypoint where
  R :: Waypoint
  V :: Waypoint
  B :: Waypoint
  G :: Waypoint
  Y :: Waypoint
  O :: Waypoint
  deriving (Show, Eq, Ord)


diff :: Waypoint -> Waypoint -> Int
diff R R = 6
diff R O = 1
diff R Y = 2
diff R G = 3
diff R B = 4
diff R V = 5
diff O R = 5
diff O O = 6
diff O Y = 1
diff O G = 2
diff O B = 3
diff O V = 4
diff Y R = 4
diff Y O = 5
diff Y Y = 6
diff Y G = 1
diff Y B = 2
diff Y V = 3
diff G R = 3
diff G O = 4
diff G Y = 5
diff G G = 6
diff G B = 1
diff G V = 2
diff B R = 2
diff B O = 3
diff B Y = 4
diff B G = 5
diff B B = 6
diff B V = 1
diff V R = 1
diff V O = 2
diff V Y = 3
diff V G = 4
diff V B = 5
diff V V = 6