module Common.Int (digits, toInt, digitsBase, octal)  where

import Data.Char (digitToInt)

digits :: Int -> [Int]
digits n = map digitToInt $ show n

toInt :: [Int] -> Int
toInt = foldl (\acc d -> acc * 10 + d) 0

digitsBase :: Int -> Int -> [Int]
digitsBase base n
  | n == 0 = [0]
  | otherwise = go n []
  where
    go 0 acc = acc
    go m acc = go (m `div` base) (m `mod` base : acc)

octal :: Int -> Int
octal n = toInt (digitsBase 8 n)