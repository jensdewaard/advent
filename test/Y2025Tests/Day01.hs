module Y2025Tests.Day01 (tests) where

import Test.Framework
import Challenges.Y2025.Day01 (clicks)
import Test.Framework.Providers.HUnit
import Test.HUnit (assertEqual)

tests :: Test
tests = testGroup "2025/01" [
        testCase "L68" $ assertEqual "50 -> L68," 1 (clicks 50 (-68))
      , testCase "L30" $ assertEqual "82 -> L52," 0 (clicks 82 (-30))
      , testCase "R48" $ assertEqual "52 -> R48," 0 (clicks 52 48)
      , testCase "L5" $ assertEqual "0 -> 95," 0 (clicks 0 (-5))
      , testCase "R60" $ assertEqual "95 -> 55," 1 (clicks 95 55)
      , testCase "L55" $ assertEqual "55 -> L55," 0 (clicks 55 (-55))
      , testCase "L1" $ assertEqual "0 -> 99," 0 (clicks 0 (-1))
      , testCase "L99" $ assertEqual "99 -> L99," 0 (clicks 99 (-99))
      , testCase "R14" $ assertEqual "0 -> R14," 0 (clicks 0 14)
      , testCase "L82" $ assertEqual "14 -> L82," 1 (clicks 14 (-82))
    ]
