{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
module Geometry.Test.Trail
    (
      tests
    ) where

import           Data.Fixed            (mod')

import           Test.Tasty            (TestTree)
import           Test.Tasty.QuickCheck

import           Geometry
import           Geometry.Trail        (linePoints)

import           Linear.Affine
import           Linear.Metric
import           Linear.V2
import           Linear.Vector

------------------------------------------------------------------------
-- Generators
------------------------------------------------------------------------

genCoord :: Gen Double
genCoord = choose (-5, 5)

genV2 :: Gen (V2 Double)
genV2 = V2 <$> genCoord <*> genCoord

genSegment :: Gen (Segment V2 Double)
genSegment = oneof
  [ straight <$> genV2
  , bezier3 <$> genV2 <*> genV2 <*> genV2
  ]

instance Arbitrary (V2 Double) where
  arbitrary = genV2

instance Arbitrary (Point V2 Double) where
  arbitrary = P <$> genV2

instance Arbitrary (Line V2 Double) where
  arbitrary = do
    k <- choose (1, 4)
    lineFromSegments <$> vectorOf k genSegment

instance Arbitrary (Loop V2 Double) where
  arbitrary = do
    k <- choose (1, 4)
    loopFromSegments
      <$> vectorOf k genSegment
      <*> oneof [pure linearClosing, cubicClosing <$> genV2 <*> genV2]

instance Arbitrary (Trail V2 Double) where
  arbitrary = oneof [wrapLine <$> arbitrary, wrapLoop <$> arbitrary]

instance (Arbitrary a, V a ~ V2, N a ~ Double) => Arbitrary (Located a) where
  arbitrary = at <$> arbitrary <*> arbitrary

-- | A parameter possibly outside the domain, as in the
--   diagrams-lib #331 regression tests.
newtype Param = Param Double deriving Show

instance Arbitrary Param where
  arbitrary = Param <$> choose (-0.5, 1.5)

-- | A parameter within the domain [0,1].
newtype UnitParam = UnitParam Double deriving Show

instance Arbitrary UnitParam where
  arbitrary = UnitParam <$> choose (0, 1)

------------------------------------------------------------------------
-- Approximate equality
------------------------------------------------------------------------

epsE :: Double
epsE = 1.0e-8

(=~) :: V2 Double -> V2 Double -> Bool
a =~ b = norm (a ^-^ b) < epsE * (1 + norm a + norm b)

(.=~.) :: Point V2 Double -> Point V2 Double -> Bool
p .=~. q = (p .-. origin) =~ (q .-. origin)

------------------------------------------------------------------------
-- Tests
------------------------------------------------------------------------

tests :: [TestTree]
tests =
    [ testProperty "atParam 0 = atStart, atParam 1 = atEnd (Line)" $
        \(l :: Line V2 Double) ->
          (l `atParam` 0) =~ atStart l &&
          (l `atParam` 1) =~ atEnd l

    , testProperty "atParam 0 = atStart, atParam 1 = atEnd (Trail)" $
        \(t :: Trail V2 Double) ->
          (t `atParam` 0) =~ atStart t &&
          (t `atParam` 1) =~ atEnd t

    , testProperty "atParam 0 = atStart, atParam 1 = atEnd (Located Line)" $
        \(ll :: Located (Line V2 Double)) ->
          (ll `atParam` 0) .=~. atStart ll &&
          (ll `atParam` 1) .=~. atEnd ll

    , testProperty "atParam agrees with segment join points (Line)" $
        \(l :: Line V2 Double) ->
          let n  = numSegments l
              ps = linePoints (l `at` origin)
          in  and [ (l `atParam` (fromIntegral k / fromIntegral n))
                      =~ (ps !! k .-. origin)
                  | k <- [0 .. n] ]

    , testProperty "splitAtParam endpoints (Line)" $
        \(l :: Line V2 Double) (UnitParam t) ->
          let (l1, l2) = splitAtParam l t
          in  atEnd l1 =~ (l `atParam` t) &&
              (atEnd l1 ^+^ atEnd l2) =~ atEnd l

    , testProperty "splitAtParam parameterisation (single-segment Line)" $
        \(UnitParam t) (UnitParam u) -> forAll genSegment $ \seg ->
          let l = lineFromSegments [seg] :: Line V2 Double
              (l1, l2) = splitAtParam l t
          in  (l1 `atParam` u) =~ (l `atParam` (t * u)) &&
              (l2 `atParam` u) =~ ((l `atParam` (t + (1 - t) * u)) ^-^ (l `atParam` t))

    , testProperty "section parameterisation (single-segment Line)" $
        \(Param a) (Param b) (UnitParam t) -> forAll genSegment $ \seg ->
          let l = lineFromSegments [seg] :: Line V2 Double
              s = section l a b
          in  (s `atParam` t) =~ ((l `atParam` (a + (b - a) * t)) ^-^ (l `atParam` a))

    , testProperty "section on Line matches section on FixedSegment" $
        \(ll :: Located (Line V2 Double)) (Param p1) (Param p2) ->
          sectionLineSectionFixedSegment ll p1 p2

    , testProperty "section endpoints match parameters (Located Line)" $
        \(ll :: Located (Line V2 Double)) (Param a) (Param b) ->
          let s = section ll a b
          in  (ll `atParam` a) .=~. (s `atParam` 0) &&
              (ll `atParam` b) .=~. (s `atParam` 1)

    , testProperty "section where a parameter is 0 or 1 (Located Line)" $
        \(ll :: Located (Line V2 Double)) (Param a) ->
          let l = section ll 0 a
              r = section ll a 1
          in  (ll `atParam` 0) .=~. (l `atParam` 0) &&
              (ll `atParam` a) .=~. (l `atParam` 1) &&
              (ll `atParam` a) .=~. (r `atParam` 0) &&
              (ll `atParam` 1) .=~. (r `atParam` 1)

    , testProperty "section where a segment parameter is 0 or 1 (Located Line)" $
        \(ll :: Located (Line V2 Double)) (Param a) (NonNegative (i :: Int)) ->
          let n = numSegments (unLoc ll)
              b = fromIntegral (i `mod` (n + 1)) / fromIntegral n
              s = section ll a b
          in  (ll `atParam` a) .=~. (s `atParam` 0) &&
              (ll `atParam` b) .=~. (s `atParam` 1)

    , testProperty "section with upper parameter >= 1 (#329)" $
        \(ll :: Located (Line V2 Double)) (UnitParam a) (UnitParam x) ->
          let b = 1 + x / 2
              s = section ll a b
          in  (ll `atParam` a) .=~. (s `atParam` 0) &&
              (ll `atParam` b) .=~. (s `atParam` 1)

    , testProperty "section on Trail cuts loops open" $
        \(tr :: Trail V2 Double) (Param a) (Param b) ->
          let s  = section tr a b
              cl = cutTrail tr
          in  (s `atParam` 0) =~ zero &&
              (s `atParam` 1) =~ ((cl `atParam` b) ^-^ (cl `atParam` a))

    , testProperty "atParam wraps around (Loop)" $
        \(lp :: Loop V2 Double) (Param p) ->
          (lp `atParam` p) =~ (cutLoop lp `atParam` (p `mod'` 1))

    , testProperty "loop starts and ends at its start (Loop)" $
        \(lp :: Loop V2 Double) ->
          (lp `atParam` 0) =~ zero &&
          (lp `atParam` 1) =~ zero

    , testProperty "arcLength of linear segments = sum of offset norms" $
        \(vs :: [V2 Double]) ->
          let l = fromOffsets vs :: Line V2 Double
          in  abs (arcLength 1.0e-9 l - sum (map norm vs)) < 1.0e-6

    , testProperty "arcLength of a straight line = norm of its offset" $
        \(p :: Point V2 Double) (q :: Point V2 Double) ->
          let l = p ~~ q :: Located (Line V2 Double)
          in  abs (stdArcLength l - norm (q .-. p)) < 1.0e-6

    , testProperty "arcLengthToParam inverts arc length (Line)" $
        \(l :: Line V2 Double) (UnitParam s) ->
          let eps   = 1.0e-6
              total = arcLength eps l
              p     = arcLengthToParam eps l (s * total)
              l1    = fst (splitAtParam l p)
          in  abs (arcLength eps l1 - s * total) < 1.0e-4

    , testProperty "tangentAtParam matches tangent end values (Line)" $
        \(l :: Line V2 Double) ->
          (l `tangentAtParam` 0) =~ tangentAtStart l &&
          (l `tangentAtParam` 1) =~ tangentAtEnd l

    -- Note: for a closed trail, @tangentAtParam t 1@ wraps around to
    -- the start, whereas @tangentAtEnd@ reports the closing segment's
    -- end tangent (matching the Loop instance), so the trail instance
    -- is checked against the cut line instead.
    , testProperty "tangent end values match the cut line (Trail)" $
        \(t :: Trail V2 Double) ->
          let l = withLine id t
          in  tangentAtStart t =~ tangentAtStart l &&
              tangentAtEnd t =~ tangentAtEnd l
    ]

-- Ported from the tests of diagrams-lib PR #331: the first and last
-- segments of a section of a line must match the corresponding
-- sections of the underlying fixed segments.
sectionLineSectionFixedSegment
  :: Located (Line V2 Double) -> Double -> Double -> Bool
sectionLineSectionFixedSegment t p1 p2 =
    fsApprox aSecT aSecFS && fsApprox bSecT bSecFS
  where
    a = min p1 p2
    b = max p1 p2
    t' = section t a b

    segs  = fixTrail (mapLoc wrapLine t)
    segs' = fixTrail (mapLoc wrapLine t')

    aSecT = head segs'
    bSecT = last segs'

    (aSegIx, a') = splitParam a
    (bSegIx, b') = splitParam b

    aSecFS = section (segs !! aSegIx) a' x
      where x = if aSegIx == bSegIx then b' else 1
    bSecFS = section (segs !! bSegIx) x b'
      where x = if aSegIx == bSegIx then a' else 0

    n = length segs

    splitParam p
      | p <  0    = (0    , p           * fromIntegral n)
      | p >= 1    = (n - 1, 1 + (p - 1) * fromIntegral n)
      | otherwise = let x = p * fromIntegral n
                        m = x `mod'` 1
                    in  (floor (x - m), m)

fsApprox :: FixedSegment V2 Double -> FixedSegment V2 Double -> Bool
fsApprox x y =
  and [ (x `atParam` u) .=~. (y `atParam` u) | u <- [0, 0.25, 0.5, 0.75, 1] ]
