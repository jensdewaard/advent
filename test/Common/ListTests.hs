module Common.ListTests (tests) where

import Common.List (swapElems, differences)
import Test.QuickCheck ((==>), Property)
import Test.Framework (Test, testGroup)
import Test.Framework.Providers.QuickCheck2 (testProperty)

prop_swapelems_refl :: Int -> String -> Bool
prop_swapelems_refl n s = swapElems n n s == swapElems n n s

prop_swapelems_comm :: Int -> Int -> String -> Bool
prop_swapelems_comm n m s = swapElems n m s == swapElems m n s

prop_differences_oneshorter :: (Eq a, Num a) => [a] -> Property
prop_differences_oneshorter ns = ns /= [] ==> length ns == length (differences ns) + 1

prop_differences_scanl_reverses :: (Eq a, Num a) => [a] -> Property
prop_differences_scanl_reverses ns = ns /= [] ==> scanl (+) (head ns) (differences ns) == ns

prop_differences_empty :: Bool
prop_differences_empty = null (differences [])

tests :: Test
tests = testGroup "List" [ 
        testProperty "1" prop_swapelems_refl,
        testProperty "2" prop_swapelems_comm,
        testProperty "5" prop_differences_empty
        ]
