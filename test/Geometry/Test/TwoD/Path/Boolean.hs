{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Tests for "Geometry.TwoD.Path.Boolean": the membership oracle
--   property (the semantic definition of the four operations),
--   metamorphic properties, and unit tests on hand-checked shapes.
module Geometry.Test.TwoD.Path.Boolean
    (
      tests
    ) where

import           Data.Maybe                      (fromMaybe)

import           Test.Tasty                      (TestTree)
import           Test.Tasty.HUnit                (assertBool, testCase, (@?=))
import           Test.Tasty.QuickCheck

import           Control.Lens                    (each, toListOf)

import           Geometry                        hiding ((===))
import           Geometry.TwoD.Path              (FillRule (..))
import qualified Geometry.TwoD.Path.Boolean      as B
import           Geometry.TwoD.Path.Intersection (splitTrailAt)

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

      -- shared / coincident boundaries
    , testCase "self operations: op a a (square and circle)" $ do
        let go :: Path V2 Double -> IO ()
            go a = do
              let ins = mkP2 0.05 0.03  -- interior for both shapes
              nLoops (B.difference Winding a a) @?= 0
              nLoops (B.exclusion Winding a a)  @?= 0
              resIn (B.union Winding (a <> a)) ins        @?= True
              nLoops (B.union Winding (a <> a))           @?= 1
              resIn (B.intersection Winding a a) ins      @?= True
              nLoops (B.intersection Winding a a)         @?= 1
        go (square 1)
        go (circle 1)

    , testCase "union EvenOdd (a <> a) is empty (doubled winding)" $
        nLoops (B.union EvenOdd (circle 1 <> circle 1 :: Path V2 Double)) @?= 0

    , testCase "two squares sharing an edge" $ do
        let a = square 1                       :: Path V2 Double
            b = translate (V2 1 0) (square 1)  :: Path V2 Double
            pts = [mkP2 0.25 0, mkP2 1.25 0, mkP2 3 0]
            u = B.union Winding (a <> b)
            i = B.intersection Winding a b
            d = B.difference Winding a b
            x = B.exclusion Winding a b
        -- union: one hexagonal outline, no interior edge
        (nLoops u, pathLen u) @?= (1, 6)
        map (resIn u) pts @?= [True, True, False]
        -- intersection: empty (or degenerate), no crash
        nLoops i @?= 0
        -- difference: the original a
        (nLoops d, pathLen d) @?= (1, 4)
        map (resIn d) pts @?= [True, False, False]
        -- exclusion: same as the union
        (nLoops x, pathLen x) @?= (1, 6)
        map (resIn x) pts @?= [True, True, False]

    , testCase "shared edge with different segmentation" $ do
        -- b's left edge is a's right edge, but split into two segments
        let a = translate (V2 0.5 0.5) (square 1) :: Path V2 Double
            b = toPath (loopFromSegments
                  [ straight (V2 0 (-0.5)), straight (V2 0 (-0.5))
                  , straight (V2 1 0), straight (V2 0 1) ]
                  linearClosing `at` mkP2 1 1) :: Path V2 Double
            u = B.union Winding (a <> b)
        (nLoops u, pathLen u) @?= (1, 6)
        nLoops (B.intersection Winding a b) @?= 0

    , testCase "partially shared edge (offset squares)" $ do
        let a = square 1 :: Path V2 Double
            b = translate (V2 1 0.5) (square 1) :: Path V2 Double
            u = B.union Winding (a <> b)
        (nLoops u, pathLen u) @?= (1, 7)
        map (resIn u) [mkP2 0 0, mkP2 1.2 0.6, mkP2 1.2 (-0.4)]
          @?= [True, True, False]

    , testCase "coincident circles with different segmentation" $ do
        let a = circle 1 :: Path V2 Double
            t = head (toListOf each a)
            ln = mconcat [ withTrail id cutLoop (unLoc p)
                         | p <- splitTrailAt t [0.1, 0.35, 0.6, 0.9] ]
            b = toPath (glueLine ln `at` loc t) :: Path V2 Double
            u = B.union Winding (a <> b)
        nLoops u @?= 1
        map (resIn u) [mkP2 0 0, mkP2 0.9 0, mkP2 1.1 0] @?= [True, True, False]
        assertBool "union arc length is the input circle's perimeter"
          (abs (pathLen u - pathLen a) < 1e-6)
        nLoops (B.difference Winding a b) @?= 0

      -- within-loop self-intersections
    , testCase "figure-eight (bowtie): both lobes fill, both rules" $ do
        let pts = [ mkP2 0.5 0.15, mkP2 0.5 0.85   -- lobe interiors
                  , mkP2 0.1 0.5, mkP2 (-1) 0.5 ]  -- outside
        mapM_ (fig8Oracle bowtie) [(f, p) | f <- [Winding, EvenOdd], p <- pts]

    , testCase "single-cubic figure-eight: both lobes fill, both rules" $ do
        let pts = [ mkP2 0.5 0.2, mkP2 0.5 1.5, mkP2 0.5 2.2  -- lobe interiors
                  , mkP2 3 3, mkP2 (-0.5) 0.5 ]               -- outside
        mapM_ (fig8Oracle cubicFig8) [(f, p) | f <- [Winding, EvenOdd], p <- pts]

    , testCase "figure-eight ops with itself terminate and satisfy the oracle" $ do
        let pts = [mkP2 0.5 0.2, mkP2 0.5 1.5, mkP2 3 3]
        mapM_ (\p -> resIn (B.union Winding (cubicFig8 <> cubicFig8)) p
                       @?= inside Winding cubicFig8 p) pts
        nLoops (B.difference Winding cubicFig8 cubicFig8) @?= 0
        nLoops (B.exclusion Winding cubicFig8 cubicFig8)  @?= 0
        mapM_ (\p -> resIn (B.intersection Winding cubicFig8 cubicFig8) p
                       @?= inside Winding cubicFig8 p) pts
        mapM_ (\p -> resIn (B.union Winding (bowtie <> bowtie)) p
                       @?= inside Winding bowtie p)
              [mkP2 0.5 0.15, mkP2 0.5 0.85, mkP2 (-1) 0.5]

    , testCase "nested translated circles regionize to one loop" $ do
        -- regression: a phantom self-intersection at the big circle's
        -- closing vertex made regionize cut it and emit a spurious
        -- extra loop, breaking intersection/union at points near it
        let a = translate (V2 0.036539191736 (-0.9226505740068078))
                  (circle 1.3998224421345065 <> circle 0.43462568255416795)
                  :: Path V2 Double
            b = translate (V2 0.0889374408119 (-0.37369479979654185))
                  (circle 1.5399055207558767 <> circle 0.6251372748898004)
                  :: Path V2 Double
            p = mkP2 0.13292917774365698 (-2.1580989693805694)
        nLoops (B.union' tol Winding a) @?= 1
        resIn (B.intersection' tol Winding a b) p @?= False
        resIn (B.union' tol Winding (a <> b)) p @?= True

      -- sliver filtering
    , testCase "near-tangent circles: tiny lens or empty, never NaN" $ do
        let a = circle 1 :: Path V2 Double
            wellFormed p = all okSeg (concatMap fixTrail (toListOf each p))
            okSeg s = all okP [s `atParam` u | u <- [0, 0.25, 0.5, 0.75, 1]]
            okP (P (V2 x y)) = not (isNaN x || isInfinite x
                                    || isNaN y || isInfinite y)
            run d = do
              let b  = translate (V2 d 0) (circle 1) :: Path V2 Double
                  i  = B.intersection Winding a b
                  u  = B.union Winding (a <> b)
              assertBool ("intersection well-formed at d=" ++ show d)
                (wellFormed i)
              assertBool ("union well-formed at d=" ++ show d) (wellFormed u)
              -- any lens must be tiny; empty is fine too
              assertBool ("lens is tiny or empty at d=" ++ show d)
                (pathLen i < 0.1)
              -- union stays sane: covers both centres, excludes far point
              map (resIn u) [mkP2 0 0, mkP2 d 0, mkP2 5 0]
                @?= [True, True, False]
        mapM_ run [2 - 1e-9, 2, 2 + 1e-9, 2 - 1e-6, 2 - 1e-4]

    , testCase "internally tangent circles: difference has no sliver" $ do
        let a = circle 1 :: Path V2 Double
            b = translate (V2 0.5 0) (circle 0.5) :: Path V2 Double
            -- b touches a internally at (1, 0)
            d = B.difference Winding a b
            u = B.union Winding (a <> b)
        map (resIn d) [mkP2 (-0.5) 0, mkP2 0.75 0, mkP2 2 0]
          @?= [True, False, False]
        -- union of internally tangent circles is just the outer circle
        map (resIn u) [mkP2 0 0, mkP2 0.75 0, mkP2 2 0]
          @?= [True, True, False]

    , testProperty "membership oracle on shared-edge rectangle pairs" $
        \(SharedOps a b ps) -> conjoin
          [ counterexample (show (name, p)) $
              resIn (op tol Winding a b) p ===
                combine (inside Winding a p) (inside Winding b p)
          | (name, op, combine) <-
              [ ("union",        \t f x y -> B.union' t f (x <> y), (||))
              , ("intersection", B.intersection', (&&))
              , ("difference",   B.difference', \x y -> x && not y)
              , ("exclusion",    B.exclusion', (/=)) ]
          , p <- ps ]
    ]
  where
    nLoops :: Path V2 Double -> Int
    nLoops = length . toListOf each

    pathLen :: Path V2 Double -> Double
    pathLen p = sum [ arcLength 1e-8 (unLoc t) | t <- toListOf each p ]

    -- union of a self-intersecting path agrees with raw fill-rule
    -- membership of the input
    fig8Oracle :: Path V2 Double -> (FillRule, P2 Double) -> IO ()
    fig8Oracle f8 (fill, p) =
      resIn (B.union fill f8) p @?= inside fill f8 p

-- A closed bowtie polyline crossing itself at (0.5, 0.5): lobes below
-- y=0.5 and above y=0.5.
bowtie :: Path V2 Double
bowtie = toPath (wrapLoop lp `at` origin)
  where
    lp = loopFromSegments
      [straight (V2 1 0), straight (V2 (-1) 1), straight (V2 1 0)]
      linearClosing

-- A figure-eight from a single self-crossing cubic (crossing at
-- (0.5, 0.9)) closed with a linear segment.
cubicFig8 :: Path V2 Double
cubicFig8 = toPath (wrapLoop lp `at` mkP2 0 0)
  where
    lp = loopFromSegments [bezier3 (V2 2 3) (V2 (-1) 3) (V2 1 0)] linearClosing

-- Two rectangles sharing (part of) a vertical edge, the second one's
-- shared edge possibly subdivided, plus sample points clear of both
-- boundaries.
data SharedOps = SharedOps (Path V2 Double) (Path V2 Double) [P2 Double]

instance Show SharedOps where
  show (SharedOps a b ps) = unlines [show a, show b, show ps]

instance Arbitrary SharedOps where
  arbitrary = do
    w1 <- choose (0.8, 2); h1 <- choose (0.8, 2)
    w2 <- choose (0.8, 2); h2 <- choose (0.8, 2)
    dy <- oneof [pure 0, choose (-0.5, 0.5)]  -- full or partial edge share
    k  <- elements [1, 2, 3]                  -- subdivision of b's left edge
    let a = translate (V2 (- w1 / 2) 0) (rect w1 h1)
        b = translate (V2 0 dy) (rectSubLeft w2 h2 k)
    cand <- vectorOf 40 $
      mkP2 <$> choose (-w1 - 1, w2 + 1) <*> choose (-3, 3)
    pure (SharedOps a b (filter (\p -> clearOf a p && clearOf b p) cand))

-- An axis-aligned w x h rectangle with its left edge on x=0 (centred
-- vertically), the left edge split into k equal segments.
rectSubLeft :: Double -> Double -> Int -> Path V2 Double
rectSubLeft w h k = toPath (loopFromSegments segs linearClosing `at` mkP2 0 (h/2))
  where
    segs = replicate k (straight (V2 0 (-h / fromIntegral k)))
        ++ [straight (V2 w 0), straight (V2 0 h)]
