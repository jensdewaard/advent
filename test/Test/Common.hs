module Test.Common (lawsToTestGroup) where

import Test.Framework (Test, testGroup)
import Test.QuickCheck.Classes (Laws(..))
import Test.Framework.Providers.QuickCheck2 (testProperty)

lawsToTestGroup :: Laws -> Test
lawsToTestGroup (Laws name ps) =
  testGroup name
    [ testProperty propName prop
    | (propName, prop) <- ps
    ]
