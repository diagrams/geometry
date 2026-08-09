{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies          #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  Geometry.TwoD.Path.Intersection
-- Copyright   :  (c) 2026 diagrams team (see LICENSE)
-- License     :  BSD-style (see LICENSE)
-- Maintainer  :  diagrams-discuss@googlegroups.com
--
-- Path-level intersection primitives: intersections between and within
-- 'Path's with full trail\/segment addressing, and utilities for
-- splitting trails at parameters.  These are the low-level pieces
-- needed to implement boolean operations on paths.
--
-----------------------------------------------------------------------------

module Geometry.TwoD.Path.Intersection
  ( -- * Tolerance
    HasEps (..)

    -- * Path intersections
  , PathIntersection (..)
  , pathIntersections
  , pathIntersections'
  , pathSelfIntersections
  , pathSelfIntersections'
  , cubicSelfIntersection

    -- * Coincident (overlapping) boundaries
  , PathOverlap (..)
  , segmentOverlap
  , nearestParam
  , netLength
  , pathIntersectionsO'
  , pathSelfIntersectionsO'

    -- * Trail parameters
  , segToTrailParam

    -- * Splitting
  , splitTrailAt
  ) where

import           Data.List             (maximumBy, minimumBy, nub, sort)
import           Data.Ord              (comparing)

import           Control.Lens          (has, toListOf, each)

import           Geometry.Located
import           Geometry.Parametric   (atEnd, atParam, splitAtParam)
import           Geometry.Path
import           Geometry.Segment
import           Geometry.Space
import           Geometry.Trail
import           Geometry.TwoD.Segment (closestParam', segmentSegment)
import           Geometry.TwoD.Types

import           Linear.Affine
import           Linear.Metric
import           Linear.V2
import           Linear.Vector

------------------------------------------------------------------------
-- Tolerance
------------------------------------------------------------------------

-- | Scalar types with a standard tolerance for intersection routines.
--
--   The tolerance is used both for the termination of the
--   Bézier-clipping iteration (parameter space) and for point
--   comparisons (Euclidean space).  Note that linear's
--   'Linear.Epsilon.Epsilon' class only provides the @nearZero@
--   /predicate/, not a tolerance /value/, so it cannot parameterise
--   the clipping termination; hence a value-level class.
class Fractional n => HasEps n where
  -- | The standard tolerance for @n@.
  eps :: n

-- | @1e-8@, matching the default tolerance of 'Geometry.TwoD.Path.intersectPointsP'.
instance HasEps Double where
  eps = 1e-8

-- | @1e-6@, matching the scale of linear's @Epsilon Float@ instance.
instance HasEps Float where
  eps = 1e-6

------------------------------------------------------------------------
-- Path intersections
------------------------------------------------------------------------

-- | An intersection between (or within) paths, addressed down to the
--   segment level.  Trail and segment indices refer to the order given
--   by 'fixPath'; parameters are on the individual 'FixedSegment's (use
--   'segToTrailParam' to convert to a global trail parameter).
data PathIntersection n = PathIntersection
  { piTrailA :: !Int    -- ^ Index of the trail in the first path.
  , piTrailB :: !Int    -- ^ Index of the trail in the second path.
  , piSegA   :: !Int    -- ^ Segment index within trail A.
  , piSegB   :: !Int    -- ^ Segment index within trail B.
  , piParamA :: !n      -- ^ Parameter on segment A.
  , piParamB :: !n      -- ^ Parameter on segment B.
  , piPoint  :: !(P2 n) -- ^ The point of intersection.
  } deriving (Show, Eq)

-- | All intersections between two paths, with full addressing.  The
--   points visited agree with 'Geometry.TwoD.Path.intersectPointsP'.
--
--   Pairs of exactly coincident segments are skipped: Bézier clipping
--   does not terminate for coincident cubics, and overlap handling is
--   a boolean-ops level concern.
pathIntersections
  :: (HasEps n, OrderedField n)
  => Path V2 n -> Path V2 n -> [PathIntersection n]
pathIntersections = pathIntersections' eps

-- | Like 'pathIntersections', with an explicit tolerance.
pathIntersections'
  :: OrderedField n
  => n -> Path V2 n -> Path V2 n -> [PathIntersection n]
pathIntersections' e pa pb =
  [ PathIntersection ti tj si sj ta tb p
  | (ti, sa)     <- zip [0..] (fixPath pa)
  , (tj, sb)     <- zip [0..] (fixPath pb)
  , (si, s1)     <- zip [0..] sa
  , (sj, s2)     <- zip [0..] sb
  , s1 /= s2
  , (ta, tb, p)  <- segmentSegment e s1 s2
  ]

-- | All self-intersections of a path: crossings between distinct
--   trails of the path, crossings between distinct segments within
--   each trail, and self-crossings of individual cubic segments.  For
--   within-trail intersections only pairs with @'piSegA' < 'piSegB'@
--   (or, for a segment crossing itself, @'piParamA' < 'piParamB'@) are
--   reported, and the shared-endpoint touch of consecutive segments
--   (including a loop's closing wrap-around) is excluded; see the note
--   on the exclusion window below.
pathSelfIntersections
  :: (HasEps n, OrderedField n)
  => Path V2 n -> [PathIntersection n]
pathSelfIntersections = pathSelfIntersections' eps

-- | Like 'pathSelfIntersections', with an explicit tolerance.
--   Coincident (sub-)segment overlaps and degenerate (near-zero)
--   segments are skipped; see 'pathSelfIntersectionsO''.
pathSelfIntersections' :: OrderedField n => n -> Path V2 n -> [PathIntersection n]
pathSelfIntersections' e = fst . pathSelfIntersectionsO' e (32 * e)

-- | The two parameters @(t1, t2)@, @t1 < t2@, at which a cubic segment
--   crosses itself, if any.  In the power basis @B(t) = a t^3 + b t^2
--   + c t + p0@, dividing @B(t1) - B(t2) = 0@ by @(t1 - t2)@ gives the
--   linear system @a (s^2 - q) + b s + c = 0@ in @s = t1 + t2@ and
--   @q = t1 t2@, from which @t1@ and @t2@ are the roots of
--   @z^2 - s z + q@.  Only strictly interior, well-separated parameter
--   pairs are reported.  Linear segments never self-intersect.
cubicSelfIntersection :: OrderedField n => FixedSegment V2 n -> Maybe (n, n)
cubicSelfIntersection (FLinear _ _) = Nothing
cubicSelfIntersection (FCubic p0 p1 p2 p3)
  | det == 0    = Nothing   -- collinear power coefficients
  | disc <= 0   = Nothing   -- no real (distinct) solution
  | t1 > m && t2 < 1 - m && t2 - t1 > m = Just (t1, t2)
  | otherwise   = Nothing
  where
    c1 = p1 .-. p0
    c2 = p2 .-. p0
    c3 = p3 .-. p0
    V2 ax ay = 3 *^ c1 ^-^ 3 *^ c2 ^+^ c3
    V2 bx by = (-6) *^ c1 ^+^ 3 *^ c2
    V2 cx cy = 3 *^ c1
    det  = ax * by - bx * ay
    va   = (bx * cy - by * cx) / det   -- s^2 - q
    s    = (ay * cx - ax * cy) / det   -- t1 + t2
    q    = s * s - va                  -- t1 * t2
    disc = s * s - 4 * q
    r    = sqrt disc
    t1   = (s - r) / 2
    t2   = (s + r) / 2
    m    = 1e-6  -- parameter margin: endpoint cusps are not crossings

------------------------------------------------------------------------
-- Coincident (overlapping) boundaries
------------------------------------------------------------------------

-- | A coincident (sub-)segment overlap between two path segments: the
--   two segments run along each other, within a proximity radius, over
--   the given parameter ranges.  Addressing is as in
--   'PathIntersection'.  'poRangeA' is increasing; 'poRangeB' is
--   decreasing when the two segments traverse the shared piece in
--   opposite directions.  Matching ends pair up: @fst poRangeA@
--   corresponds to @fst poRangeB@.
data PathOverlap n = PathOverlap
  { poTrailA :: !Int
  , poTrailB :: !Int
  , poSegA   :: !Int
  , poSegB   :: !Int
  , poRangeA :: !(n, n)
  , poRangeB :: !(n, n)
  } deriving (Show, Eq)

-- | The parameter of the point on a segment nearest to the given
--   point, together with the distance to it.  Considers the endpoints
--   as well as the interior critical points from 'closestParam''.
nearestParam :: OrderedField n => n -> FixedSegment V2 n -> P2 n -> (n, n)
nearestParam e seg p =
  minimumBy (comparing snd)
    [ (t, norm (seg `atParam` t .-. p))
    | t <- 0 : 1 : filter (\t -> t > 0 && t < 1) (closestParam' e seg p) ]

-- | Detect a coincident overlap between two segments: a pair of
--   parameter ranges over which the segments run along each other
--   within the given radius.  Returns 'Nothing' for pure crossings and
--   for contacts shorter than the radius (those are left to the
--   Bézier clipper).
--
--   Candidate overlap ends are found by projecting each segment's
--   endpoints onto the other segment; the candidate range is then
--   verified by sampling interior points of one segment against the
--   other.  The check is tolerance-based: segments within @radius@ of
--   each other over a stretch are reported as overlapping even if not
--   exactly coincident (e.g. near-tangent contacts), which matches the
--   snap-rounding of intersection points downstream.
segmentOverlap
  :: OrderedField n
  => n  -- ^ tolerance (for 'closestParam'')
  -> n  -- ^ proximity radius
  -> FixedSegment V2 n -> FixedSegment V2 n
  -> Maybe ((n, n), (n, n))
segmentOverlap e r sa sb
  | length cands < 2       = Nothing
  | chord <= r             = Nothing  -- point contact, not an overlap
  | all interiorClose mids = Just ((ta0, ta1), (tb0, tb1))
  | otherwise              = Nothing
  where
    -- candidate (parameter on A, parameter on B) pairs at which an
    -- overlap could start or end: each segment's endpoints projected
    -- onto the other segment
    cands =
      [ (ta, tb)
      | tb <- [0, 1]
      , let (ta, d) = nearestParam e sa (sb `atParam` tb), d < r ] ++
      [ (ta, tb)
      | ta <- [0, 1]
      , let (tb, d) = nearestParam e sb (sa `atParam` ta), d < r ]

    (ta0, tb0) = minimumBy (comparing fst) cands
    (ta1, tb1) = maximumBy (comparing fst) cands

    chord = norm (sa `atParam` ta1 .-. sa `atParam` ta0)

    mids = [ ta0 + u * (ta1 - ta0) | u <- [0.25, 0.5, 0.75] ]
    interiorClose t = snd (nearestParam e sb (sa `atParam` t)) < r

-- | Like 'pathIntersections'', but additionally detects coincident
--   overlaps (given a proximity radius, second argument) between
--   segment pairs.  Overlapping pairs are reported in the second
--   component and are /not/ run through the Bézier clipper (which does
--   not terminate on coincident curves).
pathIntersectionsO'
  :: OrderedField n
  => n -> n -> Path V2 n -> Path V2 n
  -> ([PathIntersection n], [PathOverlap n])
pathIntersectionsO' e r pa pb =
  ( concat [ [ PathIntersection ti tj si sj ta tb p | (ta, tb, p) <- is ]
           | (ti, tj, si, sj, Right is) <- results ]
  , [ PathOverlap ti tj si sj ra rb
    | (ti, tj, si, sj, Left (ra, rb)) <- results ] )
  where
    results =
      [ (ti, tj, si, sj, res)
      | (ti, sa)  <- zip [0..] (fixPath pa)
      , (tj, sb)  <- zip [0..] (fixPath pb)
      , (si, s1)  <- zip [0..] sa
      , (sj, s2)  <- zip [0..] sb
      , res <- pairResult e r s1 s2
      ]

-- Overlap or intersections of one segment pair; the box prefilter
-- keeps the (relatively expensive) overlap projection off distant
-- pairs.  Degenerate (sub-radius) segments -- notably the zero-length
-- closing segments of loops that end where they start -- are skipped
-- entirely: they cannot hold a stable intersection and the Bézier
-- clipper produces meaningless parameters against them.
pairResult
  :: OrderedField n
  => n -> n -> FixedSegment V2 n -> FixedSegment V2 n
  -> [Either ((n, n), (n, n)) [(n, n, P2 n)]]
pairResult e r s1 s2
  | degenerateSeg r s1 || degenerateSeg r s2 = []
  | segBoxesNear r s1 s2
  , Just o <- segmentOverlap e r s1 s2
  = [Left o]
  | s1 == s2  = []   -- identical: full overlap (caught above); guard anyway
  | otherwise = [Right (segmentSegment e s1 s2)]

-- Control polygon within the given radius of the start point (an
-- upper bound for the curve, by the convex hull property).
degenerateSeg :: OrderedField n => n -> FixedSegment V2 n -> Bool
degenerateSeg r s = case s of
    FLinear a b     -> all (near a) [b]
    FCubic a b c d  -> all (near a) [b, c, d]
  where near a p = norm (p .-. a) < r

-- | Control-polygon length of a fixed segment: an upper bound for its
--   arc length (convex hull property), and at least the chord length.
netLength :: Floating n => FixedSegment V2 n -> n
netLength (FLinear a b)    = norm (b .-. a)
netLength (FCubic a b c d) =
  norm (b .-. a) + norm (c .-. b) + norm (d .-. c)

segBoxesNear :: OrderedField n => n -> FixedSegment V2 n -> FixedSegment V2 n -> Bool
segBoxesNear r s1 s2 = nearIn vx && nearIn vy
  where
    ctrls (FLinear a b)      = [a, b]
    ctrls (FCubic a b c d)   = [a, b, c, d]
    xs1 = [ x | P (V2 x _) <- ctrls s1 ]; ys1 = [ y | P (V2 _ y) <- ctrls s1 ]
    xs2 = [ x | P (V2 x _) <- ctrls s2 ]; ys2 = [ y | P (V2 _ y) <- ctrls s2 ]
    vx = ((minimum xs1, maximum xs1), (minimum xs2, maximum xs2))
    vy = ((minimum ys1, maximum ys1), (minimum ys2, maximum ys2))
    nearIn ((lo1, hi1), (lo2, hi2)) = lo1 <= hi2 + r && lo2 <= hi1 + r

-- | Like 'pathSelfIntersections'', but additionally detects coincident
--   overlaps between segment pairs (as 'pathIntersectionsO'').
--   Overlaps of consecutive segments' mere endpoint touches are not
--   reported (the contact is shorter than the radius); crossings keep
--   the shared-endpoint exclusion of 'pathSelfIntersections''.
pathSelfIntersectionsO'
  :: OrderedField n
  => n -> n -> Path V2 n
  -> ([PathIntersection n], [PathOverlap n])
pathSelfIntersectionsO' e r path =
  ( [ PathIntersection ti tj si sj ta tb p
    | (ti, tj, si, sj, Right is) <- results, (ta, tb, p) <- is ]
  , [ PathOverlap ti tj si sj ra rb
    | (ti, tj, si, sj, Left (ra, rb)) <- results ] )
  where
    trailInfos = [ (has _LocLoop t, fixTrail t) | t <- toListOf each path ]

    results = concatMap go (zip [0..] trailInfos)
    go (ti, (loop, segs)) =
         [ (ti, ti, si, si, Right [(ta, tb, s `atParam` ta)])
         | (si, s)       <- zip [0..] segs
         , Just (ta, tb) <- [cubicSelfIntersection s]
         ]
      ++ [ (ti, ti, si, sj, dropTouches a b s1 s2 res)
         | (a, (si, s1)) <- zip [0..] live
         , (b, (sj, s2)) <- drop (a + 1) (zip [0..] live)
         , res           <- pairResult e r s1 s2
         ]
      ++ [ (ti, tj, si, sj, res)
         | (tj, (_, segs')) <- drop (ti + 1) (zip [0..] trailInfos)
         , (si, s1)         <- zip [0..] segs
         , (sj, s2)         <- zip [0..] segs'
         , res              <- pairResult e r s1 s2
         ]
      where
        -- Adjacency is decided over the non-degenerate segments only:
        -- a zero-length closing segment sits between the last arc and
        -- the loop start, making the (first, last) live pair the
        -- effective wrap-around pair.
        live  = [ (k, s) | (k, s) <- zip [0..] segs, not (degenerateSeg r s) ]
        nLive = length live

        -- Consecutive segments of a trail always meet in a shared
        -- endpoint, which Bézier clipping reports as an intersection
        -- near parameters (1,0) (or (0,1) for a loop's wrap-around
        -- pair).  For a tangential contact, such as the join of a
        -- smooth curve, clipping only locates the parameters to about
        -- sqrt eps, so the exclusion window is sqrt eps rather than
        -- eps.  The reported parameters can even be entirely wrong
        -- when the touching endpoints differ by an ulp (the clipper
        -- is unreliable at zero-distance contacts), so a report whose
        -- /point/ lies within the window of the shared endpoint is
        -- excluded as well.
        w = sqrt e
        dropTouches a b s1 s2 res = case res of
          Right is -> Right [ rec | rec <- is, not (touch rec) ]
          o        -> o
          where
            scale1 = w * (1 + netLength s1 + netLength s2)
            nextTo = b == a + 1
            wrap   = loop && a == 0 && b == nLive - 1
            touch (ta, tb, p) =
                 (nextTo && (ta > 1 - w && tb < w
                             || norm (p .-. s1 `atParam` 1) < scale1))
              || (wrap   && (ta < w && tb > 1 - w
                             || norm (p .-. s1 `atParam` 0) < scale1))

------------------------------------------------------------------------
-- Trail parameters and splitting
------------------------------------------------------------------------

-- | Convert a segment index and a parameter on that segment to a
--   global parameter on the given located trail, matching the
--   uniform-by-segment parameterisation of 'atParam'.  The trail must
--   have at least one segment.
segToTrailParam :: Fractional n => Located (Trail V2 n) -> Int -> n -> n
segToTrailParam t i u = (fromIntegral i + u) / fromIntegral (numSegments (unLoc t))

-- | Split a located trail at the given global trail parameters (in any
--   order; duplicates and parameters outside @(0,1)@ are ignored),
--   returning the pieces in order.  Loops are cut open at their start
--   point, so the pieces of a loop begin and end at its start.
--
--   Cuts are made at the exact 'atParam' positions: piece @k@ ends at
--   @t \`atParam\` p_k@ under the trail's uniform-by-segment
--   parameterisation.  (Note that 'Geometry.Segment.splitAtParams'
--   rescales parameters linearly across the remainder, which is exact
--   for single segments but /not/ for multi-segment trails.)
--
--   Consecutive pieces share their endpoint values exactly: the end
--   point of piece @k@ and the start point of piece @k+1@ are the same
--   floating-point value, so the pieces can be stitched back together
--   without tolerance bookkeeping.
splitTrailAt
  :: (OrderedField n, Real n)
  => Located (Trail V2 n) -> [n] -> [Located (Trail V2 n)]
splitTrailAt t ps0 = assemble (loc t) [] chunkStream
  where
    ps   = nub . sort . filter (\x -> x > 0 && x < 1) $ ps0
    segs = toListOf segments (withTrail id cutLoop (unLoc t))
    n    = length segs

    -- (segment index, local parameter) of a global trail parameter
    locOf p = (i, x - fromIntegral i)
      where
        x = p * fromIntegral n
        i = min (n - 1) (fromInteger (floor (toRational x)))

    -- a parameter with u == 0 cuts exactly at the boundary before
    -- segment j
    boundary  = [ j | p <- ps, let (j, u) = locOf p, u == 0 ]
    cutsFor i = [ u | p <- ps, let (j, u) = locOf p, j == i, u > 0 ]

    -- split one segment at ascending local parameters; the linear
    -- rescale is exact for a single polynomial segment
    splitSeg = go 0
      where
        go _  s []       = [s]
        go u0 s (u:rest) = s1 : go u s2 rest
          where (s1, s2) = s `splitAtParam` ((u - u0) / (1 - u0))

    -- every segment part, tagged with whether a cut follows it
    chunkStream = concat (zipWith segChunks [0 ..] segs)
    segChunks j seg =
      [ (s, True) | s <- init parts ]
        ++ [ (last parts, (j + 1) `elem` boundary) ]
      where parts = splitSeg seg (cutsFor j)

    -- reassemble pieces, threading the running position so that
    -- consecutive pieces share their endpoint values exactly
    assemble pos acc ((s, cut) : rest)
      | cut       = piece : assemble (atEnd piece) [] rest
      | otherwise = assemble pos (s : acc) rest
      where piece = fromSegs pos (reverse (s : acc))
    assemble pos acc [] = [fromSegs pos (reverse acc)]

    fromSegs pos ss = wrapLine (lineFromSegments ss) `at` pos
