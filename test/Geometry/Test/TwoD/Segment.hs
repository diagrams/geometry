{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
module Geometry.Test.TwoD.Segment
    (
      tests
    ) where

import           Test.Tasty (TestTree)
import           Test.Tasty.HUnit (testCase, (@?=))
import           Test.Tasty.QuickCheck
import qualified Test.QuickCheck.Property as Q

import           Control.Lens (reversing)

import           Geometry hiding (sample, (===))
import qualified Geometry.Query as Q (sample)
import           Geometry.TwoD.Segment

import           Linear.Affine
import           Linear.Metric
import           Linear.V2
import           Linear.Vector

newtype InBox = InBox { unInBox :: Double } deriving Show

instance Arbitrary InBox where
  arbitrary = InBox <$> choose (-1, 1)

instance Arbitrary (Point V2 Double) where
  arbitrary = mkP2 <$> (unInBox <$> arbitrary)
                   <*> (unInBox <$> arbitrary)

instance Arbitrary (FixedSegment V2 Double) where
   arbitrary = oneof [FLinear <$> arbitrary <*> arbitrary, FCubic <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary]

epsT = 1.0e-9 -- parameter space epsilon
epsE = 1.0e-8 -- Euclidean space epsilon

x .=~. y = norm (x .-. y) < epsE

tests :: [TestTree]
tests =
    [ testProperty "segmentSegment" $
        \a b -> validateIntersections a b (segmentSegment epsT a b)
    ] ++ crossingsTests

-- Regression tests for the crossings ray test ('cubicCrossings'):
-- rays through segment junctions and points of tangency must not be
-- double- or miss-counted.
crossingsTests :: [TestTree]
crossingsTests =
    [ testCase "ray tangent at a junction apex of a circle (outside)" $
        -- query aligned with the top junction of the 4-cubic circle;
        -- the old root-counting test reported a spurious crossing here
        isInsideWinding (translate (V2 1 0) (circle 1) :: Path V2 Double)
                        (mkP2 0 1) @?= False

    , testCase "rays aligned with all four junctions of a circle" $ do
        let c = circle 1 :: Path V2 Double
        -- junctions at (1,0), (0,1), (-1,0), (0,-1)
        map (isInsideWinding c)
          [ mkP2 (-2)   1 , mkP2 (-2) (-1)    -- tangent junction rays, outside
          , mkP2 (-2)   0 , mkP2 0.5  0       -- through both side junctions
          , mkP2 (-0.5) 0 , mkP2 2    0       -- inside twice, then beyond
          ] @?= [False, False, False, True, True, False]

    , testCase "ray tangent at an interior apex (rotated circle)" $ do
        let c = rotate (1/8 @@ turn) (circle 1) :: Path V2 Double
        -- apex (0,1) is now interior to a segment; junctions at 45 degrees
        isInsideWinding c (mkP2 (-2) 1) @?= False
        isInsideWinding c (mkP2 0 0.5)  @?= True
        -- rays through the rotated junctions
        let s2 = sqrt 2 / 2
        isInsideWinding c (mkP2 (-2) s2) @?= False
        isInsideWinding c (mkP2 0 s2)    @?= True

    , testCase "winding sign is -1 for a clockwise circle" $
        (Q.sample (reversing (circle 1 :: Path V2 Double)) (mkP2 0 0) :: Crossings)
          @?= -1

    , testCase "junction-aligned rays on a cubic diamond" $ do
        -- a diamond built from cubic segments (control points on the
        -- chords), so its corners are cubic junctions
        let corner p q = bezier3 (v ^/ 3) (2 *^ v ^/ 3) v where v = q .-. p
            vs = [mkP2 1 0, mkP2 0 1, mkP2 (-1) 0, mkP2 0 (-1)]
            d  = toPath (loopFromSegments
                           (zipWith corner vs (drop 1 vs)) linearClosing
                         `at` head vs)
        -- ray through two opposite corners
        isInsideWinding d (mkP2 (-2) 0) @?= False
        isInsideWinding d (mkP2 0 0)    @?= True
        isInsideWinding d (mkP2 2 0)    @?= False
        -- ray tangent at the top/bottom corners
        isInsideWinding d (mkP2 (-2) 1)    @?= False
        isInsideWinding d (mkP2 (-2) (-1)) @?= False

    , testCase "junction-aligned rays on squares/polygons (linear)" $ do
        let s = square 2 :: Path V2 Double
        map (isInsideWinding s)
          [ mkP2 (-2) 1, mkP2 (-2) (-1), mkP2 0 1  -- corner-height rays
          , mkP2 0 0, mkP2 (-2) 0 ]
          @?= [False, False, False, True, False]
        -- rays through the apex and the two base corners of a triangle
        let t  = triangle 2 :: Path V2 Double
            ys = [ y | P (V2 _ y) <- concatMap (map atStart) (fixPath t) ]
        map (isInsideWinding t) [ mkP2 (-2) y | y <- ys ]
          @?= [False, False, False]
        map (isInsideWinding t) [ mkP2 0 (minimum ys), mkP2 0 (maximum ys) ]
          @?= [False, False]

    , testProperty "circle winding matches distance (junction-aligned rays)" $
        \(InBox cx) (InBox cy) (Positive dr) (InBox dx) k ->
          let r = 0.5 + dr `min` 2
              c = translate (V2 cx cy) (circle r) :: Path V2 Double
              -- query points vertically aligned with the circle's
              -- junctions (center height and the two apexes)
              y = cy + case (k :: Int) `mod` 3 of
                         0 -> 0
                         1 -> r
                         _ -> -r
              q = mkP2 (cx + 2 * dx * r) y
              d = norm (q .-. mkP2 cx cy)
          in  abs (d - r) > 0.01 * r ==>
                isInsideWinding c q === (d < r)
    ]

validateIntersections :: FixedSegment V2 Double -> FixedSegment V2 Double -> [(Double, Double, P2 Double)] -> Q.Result
validateIntersections a b [] = Q.rejected -- TODO: check for false negatives (rasterize both and look for overlap?)
validateIntersections a b is = go is
  where
    go [] = Q.succeeded
    go ((ta,tb,p):is)
      | and [ 0 <= ta && ta <= 1
            , 0 <= tb && tb <= 1
            , a `atParam` ta .=~. p
            , b `atParam` tb .=~. p
            ] = go is
      | otherwise = Q.failed
