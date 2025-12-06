module Common.CoordTests (tests) where

import Test.QuickCheck
import Test.QuickCheck.Classes (Laws(..), eqLaws, ordLaws, numLaws)
import Data.Proxy (Proxy (..))
import Common.Coord (Coord)
import Test.Framework (Test, testGroup)
import Test.Common (lawsToTestGroup)

coord :: Proxy Coord
coord = Proxy

laws :: (Ord a, Arbitrary a, Show a, Num a) => Proxy a -> [Laws]
laws p = [eqLaws p, ordLaws p, numLaws p]

tests :: Test
tests = testGroup "Coord" $ map lawsToTestGroup (laws coord)
