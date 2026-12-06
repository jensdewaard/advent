module Challenges.Y2016.Day25 (solutionA, solutionB) where
import Common.Prelude (solve)
import Challenges.Y2016.Assembunny ( mkProgram, outputs, Instruction, parseInstructionSet )
import Text.ParserCombinators.Parsec (Parser)
import Control.Arrow ((>>>), (&&&))

solutionA :: String -> String
solutionA = solve parser (\p -> head [a | a <- [1..], ok a p])
solutionB :: String -> String
solutionB = solve parser (const "")

ok :: Int -> [Instruction] -> Bool
ok a prog = take 40 (cycle [0,1]) == take 40 (outputs (mkProgram [a,0,0,0] prog))

parser :: Parser [Instruction]
parser = parseInstructionSet