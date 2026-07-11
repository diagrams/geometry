{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Tests for "Geometry.TwoD.Path.Boolean": the membership oracle
--   property (the semantic definition of the four operations),
--   metamorphic properties, and unit tests on hand-checked shapes.
module Geometry.Test.TwoD.Path.Boolean
    (
      tests
    ) where

import           Control.Exception               (ErrorCall (..), evaluate,
                                                  try)
import           Data.List                       (isInfixOf)
import           Data.Maybe                      (fromMaybe)

import           Test.Tasty                      (TestTree)
import           Test.Tasty.HUnit                (assertBool, testCase, (@?=))
import           Test.Tasty.QuickCheck

import           Control.Lens                    (each, toListOf)

import           Geometry                        hiding ((===))
import           Geometry.TwoD.Path              (FillRule (..))
import qualified Geometry.TwoD.Path.Boolean      as B

import           Linear.Affine
import           Linear.Metric

------------------------------------------------------------------------
-- Generators
------------------------------------------------------------------------

tol :: Double
tol = 1e-7

-- A single simple loop: circles, ellipses, rotated squares, and
-- convex-ish smooth cubic loops.
genShape :: Gen (Path V2 Double)
genShape = do
  dx <- choose (-1.5, 1.5)
  dy <- choose (-1.5, 1.5)
  s  <- oneof [genCircle, genEllipse, genSquare, genBlob]
  pure (translate (V2 dx dy) s)
  where
    genCircle = do
      r <- choose (0.4, 1.6)
      pure (circle r)
    genEllipse = do
      r  <- choose (0.5, 1.5)
      k  <- choose (0.35, 0.9)
      th <- choose (0, 1)
      pure (rotate (th @@ turn) (scaleX k (circle r)))
    genSquare = do
      s  <- choose (0.7, 2.5)
      th <- choose (0, 1)
      pure (rotate (th @@ turn) (square s))
    genBlob = do
      k  <- choose (4, 7 :: Int)
      rs <- vectorOf k (choose (0.7, 1.3 :: Double))
      let pts = [ mkP2 (r * cos a) (r * sin a)
                | (i, r) <- zip [0 ..] rs
                , let a = 2 * pi * fromIntegral (i :: Int) / fromIntegral k ]
      pure (cubicSpline True pts)

-- An operand: usually one loop, sometimes two nested circles (so the
-- two fill rules genuinely differ).
genOperand :: Gen (Path V2 Double)
genOperand = frequency
  [ (4, genShape)
  , (1, do dx <- choose (-1, 1)
           dy <- choose (-1, 1)
           r  <- choose (1.2, 1.8)
           q  <- choose (0.3, 0.7)
           pure (translate (V2 dx dy) (circle r <> circle (q * r))))
  ]

data Ops = Ops (Path V2 Double) (Path V2 Double) [P2 Double]

instance Show Ops where
  show (Ops a b ps) = unlines [show a, show b, show ps]

-- Two operands together with sample points that keep away from both
-- boundaries (see 'clearOf').
instance Arbitrary Ops where
  arbitrary = do
    a  <- genOperand
    b  <- genOperand
    let box = boundingBox a <> boundingBox b
        (lo, hi) = fromMaybe (mkP2 (-3) (-3), mkP2 3 3) (getCorners box)
        P (V2 lx ly) = lo
        P (V2 hx hy) = hi
        w = hx - lx
        h = hy - ly
    cand <- vectorOf 40 $
      mkP2 <$> choose (lx - 0.2 * w, hx + 0.2 * w)
           <*> choose (ly - 0.2 * h, hy + 0.2 * h)
    pure (Ops a b (filter (\p -> clearOf a p && clearOf b p) cand))

-- | Sampled distance-to-boundary test: True when the point is safely
--   away from the path (sampled minimum distance over 48 points per
--   segment, so the true distance is at least the threshold minus the
--   sampling gap; the 0.05 threshold is far above both).
clearOf :: Path V2 Double -> P2 Double -> Bool
clearOf path p = all far (concatMap fixTrail (toListOf each path))
  where
    far seg = minimum [ norm (p .-. seg `atParam` (fromIntegral i / 48))
                      | i <- [0 .. 48 :: Int] ] > 0.05

------------------------------------------------------------------------
-- The oracle
------------------------------------------------------------------------

inside :: FillRule -> Path V2 Double -> P2 Double -> Bool
inside Winding = isInsideWinding
inside EvenOdd = isInsideEvenOdd

-- result membership: outputs are winding-normalized
resIn :: Path V2 Double -> P2 Double -> Bool
resIn = isInsideWinding

-- The membership property for one op under one fill rule.  For union
-- the oracle is fill-rule membership of the combined input; for the
-- binary ops each operand is resolved per fill rule first (single-loop
-- and nested-circle operands: 'inside' with the same rule).
oracleFor
  :: FillRule -> (Bool -> Bool -> Bool)
  -> (Double -> FillRule -> Path V2 Double -> Path V2 Double -> Path V2 Double)
  -> Ops -> Property
oracleFor fill combine op (Ops a b ps) =
  conjoin
    [ counterexample (show p) $
        resIn (op tol fill a b) p === combine (inside fill a p) (inside fill b p)
    | p <- ps ]

tests :: [TestTree]
tests =
    [ testProperty "union membership oracle (both rules)" $
        \(o@(Ops a b ps)) -> conjoin
          [ counterexample (show (fill, p)) $
              resIn (B.union' tol fill (a <> b)) p ===
                inside fill (a <> b) p
          | fill <- [Winding, EvenOdd], p <- ps ]

    , testProperty "intersection membership oracle (both rules)" $
        \o -> conjoin [ oracleFor f (&&) B.intersection' o | f <- [Winding, EvenOdd] ]

    , testProperty "difference membership oracle (both rules)" $
        \o -> conjoin [ oracleFor f (\x y -> x && not y) B.difference' o
                      | f <- [Winding, EvenOdd] ]

    , testProperty "exclusion membership oracle (both rules)" $
        \o -> conjoin [ oracleFor f (/=) B.exclusion' o | f <- [Winding, EvenOdd] ]

    , testProperty "union commutative (as point sets)" $
        \(Ops a b ps) -> conjoin
          [ resIn (B.union' tol Winding (a <> b)) p ===
              resIn (B.union' tol Winding (b <> a)) p
          | p <- ps ]

    , testProperty "intersection is a subset of union" $
        \(Ops a b ps) -> conjoin
          [ counterexample (show p) $
              not (resIn (B.intersection' tol Winding a b) p)
                .||. resIn (B.union' tol Winding (a <> b)) p
          | p <- ps ]

    , testProperty "difference is disjoint from b" $
        \(Ops a b ps) -> conjoin
          [ counterexample (show p) $
              not (resIn (B.difference' tol Winding a b) p && inside Winding b p)
          | p <- ps ]

    , testProperty "results winding/even-odd agree (normalized output)" $
        \(Ops a b ps) -> conjoin
          [ isInsideWinding r p === isInsideEvenOdd r p
          | let r = B.exclusion' tol Winding a b, p <- ps ]

      -- unit tests: two overlapping unit circles
    , testCase "two overlapping circles: loop counts" $ do
        let a = circle 1                        :: Path V2 Double
            b = translate (V2 1 0) (circle 1)   :: Path V2 Double
        nLoops (B.union Winding (a <> b))  @?= 1
        nLoops (B.intersection Winding a b) @?= 1
        nLoops (B.difference Winding a b)  @?= 1
        nLoops (B.exclusion Winding a b)   @?= 2

    , testCase "two overlapping circles: membership at picked points" $ do
        let a = circle 1                        :: Path V2 Double
            b = translate (V2 1 0) (circle 1)   :: Path V2 Double
            pts = [mkP2 (-0.5) 0, mkP2 1.5 0, mkP2 0.5 0, mkP2 3 0]
        map (resIn (B.union Winding (a <> b)))  pts @?= [True,  True,  True,  False]
        map (resIn (B.intersection Winding a b)) pts @?= [False, False, True,  False]
        map (resIn (B.difference Winding a b))  pts @?= [True,  False, False, False]
        map (resIn (B.exclusion Winding a b))   pts @?= [True,  True,  False, False]

    , testCase "disjoint circles" $ do
        let a = circle 1                        :: Path V2 Double
            b = translate (V2 5 0) (circle 1)   :: Path V2 Double
        nLoops (B.union Winding (a <> b))   @?= 2
        nLoops (B.intersection Winding a b) @?= 0
        nLoops (B.difference Winding a b)   @?= 1
        nLoops (B.exclusion Winding a b)    @?= 2

    , testCase "nested circles: difference is an annulus" $ do
        let d = B.difference Winding (circle 2) (circle 1) :: Path V2 Double
        nLoops d @?= 2
        map (resIn d) [mkP2 1.5 0, mkP2 0 0, mkP2 0.5 0, mkP2 3 0]
          @?= [True, False, False, False]

    , testCase "nested same-winding circles: union differs by fill rule" $ do
        let p = circle 2 <> circle 1 :: Path V2 Double
            w = B.union Winding p
            e = B.union EvenOdd p
        nLoops w @?= 1
        nLoops e @?= 2
        map (resIn w) [mkP2 1.5 0, mkP2 0 0] @?= [True, True]
        map (resIn e) [mkP2 1.5 0, mkP2 0 0] @?= [True, False]

    , testCase "coincident boundaries are rejected with an error" $ do
        let c = circle 1 :: Path V2 Double
        r <- try (evaluate (nLoops (B.difference Winding c c)))
        case r of
          Left (ErrorCall msg) -> assertBool msg
            ("coincident boundaries not yet supported" `isInfixOf` msg)
          Right _ -> assertBool "expected an error for coincident input" False
    ]
  where
    nLoops :: Path V2 Double -> Int
    nLoops = length . toListOf each
