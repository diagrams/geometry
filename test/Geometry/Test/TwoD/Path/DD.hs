{-# LANGUAGE ScopedTypeVariables #-}
-- | Property tests for the internal compensated-arithmetic module,
--   checked against exact 'Rational' references on random and
--   adversarial near-degenerate inputs.
module Geometry.Test.TwoD.Path.DD
    (
      tests
    ) where

import           Test.Tasty                      (TestTree)
import           Test.Tasty.HUnit                (testCase, (@?=))
import           Test.Tasty.QuickCheck

import           Geometry.TwoD.Path.Internal.DD

------------------------------------------------------------------------
-- Generators
------------------------------------------------------------------------

-- A double of moderate magnitude (well within the exponent range where
-- the Veltkamp split is exact).
genD :: Gen Double
genD = oneof
  [ choose (-1e6, 1e6)
  , choose (-1, 1)
  , choose (-1e-6, 1e-6)
  , elements [0, 1, -1, 0.5, 2]
  ]

-- One unit in the last place of x, floored well above the subnormal
-- range: the exact-sign guarantee requires that no intermediate
-- product underflows (see the module docs of the DD module).
ulp :: Double -> Double
ulp x | u < 1e-120 = 1e-120
      | otherwise  = u
  where u = scaleFloat (exponent x - 53) 1

-- Perturb a double by a few ulps.
perturb :: Double -> Gen Double
perturb x = do
  k <- choose (-4, 4 :: Int)
  pure (x + fromIntegral k * ulp x)

genPoint :: Gen (Double, Double)
genPoint = (,) <$> genD <*> genD

-- Three points that are collinear up to rounding: c is computed as
-- a + t*(b-a) in Double arithmetic, so the true (rational) determinant
-- is a tiny rounding residue of either sign, or exactly zero.
genNearCollinear :: Gen ((Double, Double), (Double, Double), (Double, Double))
genNearCollinear = do
  a@(ax, ay) <- genPoint
  b@(bx, by) <- genPoint
  t  <- choose (-1, 2 :: Double)
  cx <- perturb (ax + t * (bx - ax))
  cy <- perturb (ay + t * (by - ay))
  pure (a, b, (cx, cy))

-- Three points differing only in the last few ulps.
genUlpCluster :: Gen ((Double, Double), (Double, Double), (Double, Double))
genUlpCluster = do
  (x, y) <- genPoint
  let pt = (,) <$> perturb x <*> perturb y
  (,,) <$> pt <*> pt <*> pt

-- 2x2 determinant entries with a*d ~ b*c.
genNearSingular2 :: Gen (Double, Double, Double, Double)
genNearSingular2 = do
  a <- genD `suchThat` (/= 0)
  b <- genD
  c <- genD
  d <- perturb (b * c / a)
  pure (a, b, c, d)

------------------------------------------------------------------------
-- Rational references
------------------------------------------------------------------------

rDet2 :: Double -> Double -> Double -> Double -> Ordering
rDet2 a b c d = compare (toRational a * toRational d)
                        (toRational b * toRational c)

rDet3 :: [Double] -> Ordering
rDet3 [a, b, c, d, e, f, g, h, i] =
  compare det 0
  where
    [a', b', c', d', e', f', g', h', i'] =
      map toRational [a, b, c, d, e, f, g, h, i]
    det = a' * (e' * i' - f' * h')
        - b' * (d' * i' - f' * g')
        + c' * (d' * h' - e' * g')
rDet3 _ = error "rDet3: wrong arity"

rOrient :: (Double, Double) -> (Double, Double) -> (Double, Double) -> Ordering
rOrient (ax, ay) (bx, by) (cx, cy) =
  compare ((bx' - ax') * (cy' - ay')) ((by' - ay') * (cx' - ax'))
  where
    [ax', ay', bx', by', cx', cy'] = map toRational [ax, ay, bx, by, cx, cy]

-- Relative-error assertion for double-double results.
closeDD :: DD -> Rational -> Rational -> Bool
closeDD (DD hi lo) exact scale =
  abs (toRational hi + toRational lo - exact)
    <= (2 ^^ (-99 :: Int)) * max (abs exact) (abs scale)

------------------------------------------------------------------------
-- Tests
------------------------------------------------------------------------

tests :: [TestTree]
tests =
    [ testProperty "twoSum is exact" $
        forAll ((,) <$> genD <*> genD) $ \(a, b) ->
          let (s, e) = twoSum a b
          in  toRational s + toRational e === toRational a + toRational b

    , testProperty "twoProd is exact" $
        forAll ((,) <$> genD <*> genD) $ \(a, b) ->
          let (p, e) = twoProd a b
          in  toRational p + toRational e === toRational a * toRational b

    , testProperty "ddAdd within 2^-99 of exact" $
        forAll (vectorOf 4 genD) $ \[a, b, c, d] ->
          let x = uncurry DD (twoSum a b)
              y = uncurry DD (twoSum c d)
              rx = toRational (ddHi x) + toRational (ddLo x)
              ry = toRational (ddHi y) + toRational (ddLo y)
          in  closeDD (ddAdd x y) (rx + ry) (max (abs rx) (abs ry))

    , testProperty "ddMul within 2^-99 of exact" $
        forAll (vectorOf 4 genD) $ \[a, b, c, d] ->
          let x = uncurry DD (twoProd a b)
              y = uncurry DD (twoProd c d)
              rx = toRational (ddHi x) + toRational (ddLo x)
              ry = toRational (ddHi y) + toRational (ddLo y)
          in  closeDD (ddMul x y) (rx * ry) (abs (rx * ry))

    , testProperty "ddSub self is zero" $
        forAll ((,) <$> genD <*> genD) $ \(a, b) ->
          let x = uncurry DD (twoSum a b)
          in  ddValue (ddSub x x) === 0

    , testProperty "det2Sign matches Rational (random)" $
        withMaxSuccess 1000 $ forAll (vectorOf 4 genD) $ \[a, b, c, d] ->
          det2Sign a b c d === rDet2 a b c d

    , testProperty "det2Sign matches Rational (near-singular)" $
        withMaxSuccess 1000 $ forAll genNearSingular2 $ \(a, b, c, d) ->
          det2Sign a b c d === rDet2 a b c d

    , testProperty "det3Sign matches Rational (random)" $
        withMaxSuccess 1000 $ forAll (vectorOf 9 genD) $ \es ->
          let [a, b, c, d, e, f, g, h, i] = es
          in  det3Sign a b c d e f g h i === rDet3 es

    , testProperty "det3Sign matches Rational (ulp-perturbed rows)" $
        withMaxSuccess 1000 $
        forAll (vectorOf 3 genD >>= \r -> (,) r <$> mapM perturb (r ++ r)) $
          \([a, b, c], [d, e, f, g, h, i]) ->
            det3Sign a b c d e f g h i === rDet3 [a, b, c, d, e, f, g, h, i]

    , testProperty "orient2Sign matches Rational (random)" $
        withMaxSuccess 1000 $ forAll (vectorOf 3 genPoint) $ \[a, b, c] ->
          orient2Sign a b c === rOrient a b c

    , testProperty "orient2Sign matches Rational (near-collinear)" $
        withMaxSuccess 2000 $ forAll genNearCollinear $ \(a, b, c) ->
          orient2Sign a b c === rOrient a b c

    , testProperty "orient2Sign matches Rational (ulp cluster)" $
        withMaxSuccess 2000 $ forAll genUlpCluster $ \(a, b, c) ->
          orient2Sign a b c === rOrient a b c

    , testProperty "orient2Sign antisymmetry" $
        forAll genNearCollinear $ \(a, b, c) ->
          orient2Sign a b c === flipO (orient2Sign b a c)

    , testProperty "crossSign matches Rational" $
        withMaxSuccess 1000 $ forAll (vectorOf 4 genD) $ \[ux, uy, vx, vy] ->
          crossSign ux uy vx vy ===
            compare (toRational ux * toRational vy)
                    (toRational uy * toRational vx)

    , testCase "exactly collinear points give EQ" $ do
        orient2Sign (0, 0) (1, 1) (2, 2) @?= EQ
        orient2Sign (0, 0) (0.5, 0.5) (0.25, 0.25) @?= EQ
        orient2Sign (1, 2) (1, 2) (3, 4) @?= EQ

    , testCase "exactly singular 2x2 gives EQ" $ do
        det2Sign 3 6 2 4 @?= EQ
        det2Sign 0.1 0.1 0.1 0.1 @?= EQ
        det2Sign 0 5 0 7 @?= EQ
    ]
  where
    flipO LT = GT
    flipO EQ = EQ
    flipO GT = LT
