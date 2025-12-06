import qualified Common.ListTests as List
import qualified Common.IntervalTests as Interval
import qualified Y2025Tests.Day01 as Y2025D1
import qualified Y2025Tests.Day02 as Y2025D2
import qualified Y2025Tests.Day03 as Y2025D3
import qualified Common.CoordTests as Coord
import Test.Framework (defaultMain, testGroup)

main :: IO ()
main = defaultMain 
        [ testGroup "Unit Tests" []
        , Coord.tests
        , List.tests
        , Interval.tests
        , Y2025D1.tests
        , Y2025D2.tests
        , Y2025D3.tests
        ]
