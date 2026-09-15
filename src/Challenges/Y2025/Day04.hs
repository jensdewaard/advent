module Challenges.Y2025.Day04 (solutionA, solutionB) where
import Common.Prelude (solve)
import Text.ParserCombinators.Parsec (Parser, char, (<|>))

import Common.Parsing (grid)
import Common.List (count)
import Data.Map (Map, (!), member, filterWithKey, difference)
import Common.Coord (Coord, diag, cardinal)

solutionA :: String -> String
solutionA = solve parser (length . allPushable)
solutionB :: String -> String
solutionB = solve parser papersLeft

papersLeft :: Map Coord Bool -> Int
papersLeft m = length m - (length . solB $ m)

solB :: Map Coord Bool -> Map Coord Bool
solB = until p f where
    f m = difference m (allPushable m)
    p m = null (allPushable m)

allPushable :: Map Coord Bool -> Map Coord Bool
allPushable m = filterWithKey (isPushablePaper m) m

isPushablePaper :: Map Coord Bool -> Coord -> Bool -> Bool
isPushablePaper _ _ False = False
isPushablePaper m (x,y) True = let
           ns = filter (`member` m) $ cardinal (x,y) ++ diag (x,y)
           in count (m !) ns < 4

parser :: Parser (Map Coord Bool)
parser =
    grid
    (
        do
            c <- char '.' <|> char '@'
            if c == '@'
            then return True
            else return False
    )