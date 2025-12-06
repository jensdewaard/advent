module Y2025Tests.Day03 (tests) where

import Test.Framework
import Challenges.Y2025.Day03 (maximumJoltage)
import Test.Framework.Providers.HUnit
import Test.HUnit (assertEqual, assertBool)
import Common.Int (digits)

tests :: Test
tests = testGroup "2025/01" [
        testCase "987654321111111" $ assertEqual "987654321111111" 98 (maximumJoltage $ digits 987654321111111)
    ,   testCase "811111111111119" $ assertEqual "811111111111119" 89 (maximumJoltage $ digits 811111111111119)
    ,   testCase "234234234234278" $ assertEqual "234234234234278" 78 (maximumJoltage $ digits 234234234234278)
    ,   testCase "818181911112111" $ assertEqual "818181911112111" 92 (maximumJoltage $ digits 818181911112111)
    ]
