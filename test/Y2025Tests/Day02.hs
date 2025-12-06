module Y2025Tests.Day02 (tests) where

import Test.Framework
import Challenges.Y2025.Day02 (valid)
import Test.Framework.Providers.HUnit
import Test.HUnit (assertEqual, assertBool)

tests :: Test
tests = testGroup "2025/01" [
        testCase "valid 11" $ assertEqual "11 is invalid" False (valid 11)
    ,   testCase "valid 12" $ assertBool "12 is valid" (valid 12)
    ,   testCase "valid 1188511885" $ assertEqual "1188511885 is invalid" False (valid 1188511885)
    ,   testCase "valid 999" $ assertEqual "999 is invalid" False (valid 999)
    ,   testCase "valid 1010" $ assertEqual "1010 is invalid" False (valid 1010)
    ,   testCase "valid 446446" $ assertEqual "446446 is invalid" False (valid 446446)
    ,   testCase "valid 446447" $ assertEqual "446447 is valid" True (valid 446447)
    ]
