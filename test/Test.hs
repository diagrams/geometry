import           Test.Tasty                     (TestTree, defaultMain,
                                                 testGroup)

import qualified Geometry.Test.TwoD.Segment     as TwoD.Segment

tests :: TestTree
tests = testGroup "unit tests"
    [ testGroup "TwoD.Segment" TwoD.Segment.tests
    ]

main :: IO ()
main = defaultMain tests
