module Common.Int (digits)  where

import Data.Char (digitToInt)

digits :: Int -> [Int]
digits n = map digitToInt $ show n
