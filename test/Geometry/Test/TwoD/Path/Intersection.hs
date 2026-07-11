{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
module Geometry.Test.TwoD.Path.Intersection
    (
      tests
    ) where

import           Data.List                       (nub, sort)
import qualified Data.Sequence                   as Seq

import           Test.Tasty                      (TestTree)
import           Test.Tasty.HUnit                (testCase, (@?=), assertBool)
import           Test.Tasty.QuickCheck

import           Geometry
import           Geometry.TwoD.Path.Intersection

import           Linear.Affine
import           Linear.Metric
import           Linear.Vector

------------------------------------------------------------------------
-- Generators
------------------------------------------------------------------------

genCoord :: Gen Double
genCoord = choose (-1, 1)

genV2 :: Gen (V2 Double)
genV2 = V2 <$> genCoord <*> genCoord

genP2 :: Gen (P2 Double)
genP2 = P <$> genV2

genSegment :: Gen (Segment V2 Double)
genSegment = oneof
  [ straight <$> genV2
  , bezier3 <$> genV2 <*> genV2 <*> genV2
  ]

genLocTrail :: Gen (Located (Trail V2 Double))
genLocTrail = do
  k    <- choose (1, 3)
  segs <- vectorOf k genSegment
  t    <- oneof
    [ pure . wrapLine $ lineFromSegments segs
    , wrapLoop <$> (loopFromSegments segs
        <$> oneof [pure linearClosing, cubicClosing <$> genV2 <*> genV2])
    ]
  p <- genP2
  return (t `at` p)

genPath :: Gen (Path V2 Double)
genPath = do
  k  <- choose (1, 2)
  ts <- vectorOf k genLocTrail
  return $ Path (Seq.fromList ts)

newtype TestPath = TestPath (Path V2 Double) deriving Show

instance Arbitrary TestPath where
  arbitrary = TestPath <$> genPath

newtype TestTrail = TestTrail (Located (Trail V2 Double)) deriving Show

instance Arbitrary TestTrail where
  arbitrary = TestTrail <$> genLocTrail

-- | A list of candidate split parameters, mostly inside (0,1) with
--   some outside to exercise the filtering.
newtype Params = Params [Double] deriving Show

instance Arbitrary Params where
  arbitrary = Params <$> listOf (oneof [choose (0, 1), choose (-1, 2)])

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

-- Euclidean comparison epsilon; the intersection parameters are found
-- to a parameter tolerance of 1e-8 ('eps' for Double), so points
-- recomputed via atParam can differ from piPoint by ~|velocity|*1e-8.
epsE :: Double
epsE = 1e-6

(.=~.) :: P2 Double -> P2 Double -> Bool
x .=~. y = norm (x .-. y) < epsE

-- A closed bowtie (figure-eight) polyline: exactly one crossing, at
-- (0.5, 0.5), between segments 1 and 3.
bowtie :: Path V2 Double
bowtie = toPath (wrapLoop lp `at` origin)
  where
    lp = loopFromSegments
      [straight (V2 1 0), straight (V2 (-1) 1), straight (V2 1 0)]
      linearClosing

-- A smooth open spline; visibly simple (no self-crossings).
sCurve :: Path V2 Double
sCurve = cubicSpline False
  [mkP2 0 0, mkP2 1 0.5, mkP2 2 (-0.3), mkP2 3 0.8, mkP2 4 0]

------------------------------------------------------------------------
-- Tests
------------------------------------------------------------------------

tests :: [TestTree]
tests =
    [ testProperty "pathIntersections agrees with intersectPointsP" $
        \(TestPath a) (TestPath b) ->
          let is = pathIntersections a b
              ps = intersectPointsP a b
          in  length is == length ps &&
              and (zipWith (.=~.) (map piPoint is) ps)

    , testProperty "pathIntersections addressing is consistent" $
        \(TestPath a) (TestPath b) ->
          let sa = fixPath a
              sb = fixPath b
              ok (PathIntersection ti tj si sj ta tb p) =
                and [ ti >= 0 && ti < length sa
                    , tj >= 0 && tj < length sb
                    , si >= 0 && si < length (sa !! ti)
                    , sj >= 0 && sj < length (sb !! tj)
                    , ((sa !! ti !! si) `atParam` ta) .=~. p
                    , ((sb !! tj !! sj) `atParam` tb) .=~. p
                    ]
          in  all ok (pathIntersections a b)

    , testProperty "segToTrailParam addresses the same point (single trail)" $
        \(TestTrail t) (TestTrail s) ->
          let pa = Path (Seq.fromList [t])
              pb = Path (Seq.fromList [s])
              ok i = (t `atParam` segToTrailParam t (piSegA i) (piParamA i))
                       .=~. piPoint i
          in  all ok (pathIntersections pa pb)

    , testProperty "splitTrailAt pieces share endpoints exactly" $
        \(TestTrail t) (Params ps) ->
          let pieces = splitTrailAt t ps
          in  and (zipWith (\x y -> atEnd x == atStart y) pieces (drop 1 pieces))

    , testProperty "splitTrailAt piece count" $
        \(TestTrail t) (Params ps) ->
          let ps' = nub . sort . filter (\x -> x > 0 && x < 1) $ ps
          in  length (splitTrailAt t ps) == length ps' + 1

    , testProperty "splitTrailAt cuts at the atParam positions" $
        \(TestTrail t) (Params ps) ->
          let ps'    = nub . sort . filter (\x -> x > 0 && x < 1) $ ps
              pieces = splitTrailAt t ps
          in  and (zipWith (\k p -> atEnd (pieces !! k) .=~. (t `atParam` p))
                           [0 ..] ps')

    , testProperty "splitTrailAt offsets sum to the trail offset" $
        \(TestTrail t) (Params ps) ->
          let pieces = splitTrailAt t ps
              off p  = atEnd p .-. atStart p
          in  norm (sumV (map off pieces) ^-^ (atEnd t .-. atStart t)) < 1e-9

    , testProperty "splitTrailAt arc lengths sum to the trail arc length" $
        \(TestTrail t) (Params ps) ->
          let pieces = splitTrailAt t ps
              len p  = arcLength 1e-8 (unLoc p)
          in  abs (sum (map len pieces) - arcLength 1e-8 (unLoc t)) < 1e-5

    , testProperty "rotated translated circle has no self-intersections" $
        \(InUnit theta) (InUnit vx) (InUnit vy) (Positive r) ->
          let c = translate (V2 vx vy) . rotate (theta @@ turn) $ circle (0.5 + r)
          in  null (pathSelfIntersections (c :: Path V2 Double))

    , testCase "figure-eight has exactly one self-intersection" $ do
        let is = pathSelfIntersections bowtie
        length is @?= 1
        let [i] = is
        assertBool "point is (0.5, 0.5)" (piPoint i .=~. mkP2 0.5 0.5)
        (piTrailA i, piTrailB i) @?= (0, 0)
        (piSegA i, piSegB i) @?= (1, 3)

    , testCase "smooth spline has no spurious self-intersections" $
        pathSelfIntersections sCurve @?= []

    , testCase "circle (closed, smooth) has no self-intersections" $
        pathSelfIntersections (circle 1 :: Path V2 Double) @?= []

    , testCase "two crossing circles in one path: 2 self-intersections" $ do
        let p  = circle 1 <> translate (V2 1 0) (circle 1) :: Path V2 Double
            is = pathSelfIntersections p
        length is @?= 2
        assertBool "both crossings are between trail 0 and trail 1"
          (all (\i -> (piTrailA i, piTrailB i) == (0, 1)) is)

    , testCase "cubicSelfIntersection finds the loop of a looping cubic" $ do
        let seg = FCubic (mkP2 0 0) (mkP2 2 3) (mkP2 (-1) 3) (mkP2 1 0)
                    :: FixedSegment V2 Double
        case cubicSelfIntersection seg of
          Nothing -> assertBool "expected a self-intersection" False
          Just (t1, t2) -> do
            assertBool "t1 < t2, both interior"
              (0 < t1 && t1 < t2 && t2 < 1)
            assertBool "both parameters map to the same point"
              ((seg `atParam` t1) .=~. (seg `atParam` t2))

    , testCase "cubicSelfIntersection: no crossing on simple segments" $ do
        let arc = head (concat (fixPath (circle 1 :: Path V2 Double)))
        cubicSelfIntersection arc @?= Nothing
        cubicSelfIntersection
          (FLinear (mkP2 0 0) (mkP2 1 1) :: FixedSegment V2 Double) @?= Nothing
        -- a closed cubic (endpoints equal) has the spurious (0,1)
        -- solution, which must be filtered out
        cubicSelfIntersection
          (FCubic (mkP2 0 0) (mkP2 1 2) (mkP2 (-1) 2) (mkP2 0 0)
             :: FixedSegment V2 Double) @?= Nothing

    , testProperty "cubicSelfIntersection parameters map to one point" $
        \(TestPath a) ->
          let segs = concat (fixPath a)
          in  and [ (s `atParam` t1) .=~. (s `atParam` t2)
                  | s <- segs, Just (t1, t2) <- [cubicSelfIntersection s] ]

    , testCase "no phantom self-intersection at a loop's closing vertex" $ do
        -- regression: this translated circle's closing gap is one ulp,
        -- and the Bézier clipper used to report the (first, last)
        -- segment touch with garbage parameters; the wrap-around
        -- exclusion must treat the pair as adjacent even though the
        -- degenerate closing segment sits between them
        let c = translate (V2 0.036539191736 (-0.9226505740068078))
                  (circle 1.3998224421345065) :: Path V2 Double
        pathSelfIntersections' 1e-7 c @?= []

    , testCase "single-cubic self-loop is reported (piSegA == piSegB)" $ do
        let lp = loopFromSegments
                   [bezier3 (V2 2 3) (V2 (-1) 3) (V2 1 0)] linearClosing
            p  = toPath (wrapLoop lp `at` mkP2 0 0) :: Path V2 Double
            is = pathSelfIntersections p
        length is @?= 1
        let [i] = is
        (piSegA i, piSegB i) @?= (0, 0)
        assertBool "params interior and ordered"
          (0 < piParamA i && piParamA i < piParamB i && piParamB i < 1)
    ]

-- | A value in [0,1].
newtype InUnit = InUnit Double deriving Show

instance Arbitrary InUnit where
  arbitrary = InUnit <$> choose (0, 1)
