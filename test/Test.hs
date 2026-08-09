import           Test.Tasty                     (TestTree, defaultMain,
                                                 testGroup)

import qualified Geometry.Test.Trail                  as Trail
import qualified Geometry.Test.TwoD.Path.Boolean      as TwoD.Path.Boolean
import qualified Geometry.Test.TwoD.Path.DD           as TwoD.Path.DD
import qualified Geometry.Test.TwoD.Path.Intersection as TwoD.Path.Intersection
import qualified Geometry.Test.TwoD.Segment           as TwoD.Segment

tests :: TestTree
tests = testGroup "unit tests"
    [ testGroup "TwoD.Segment" TwoD.Segment.tests
    , testGroup "Trail" Trail.tests
    , testGroup "TwoD.Path.Intersection" TwoD.Path.Intersection.tests
    , testGroup "TwoD.Path.DD" TwoD.Path.DD.tests
    , testGroup "TwoD.Path.Boolean" TwoD.Path.Boolean.tests
    ]

main :: IO ()
main = defaultMain tests
