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

    -- * Trail parameters
  , segToTrailParam

    -- * Splitting
  , splitTrailAt
  ) where

import           Data.List             (nub, sort)

import           Control.Lens          (has, toListOf, each)

import           Geometry.Located
import           Geometry.Parametric   (atEnd, splitAtParam)
import           Geometry.Path
import           Geometry.Segment
import           Geometry.Space
import           Geometry.Trail
import           Geometry.TwoD.Segment (segmentSegment)
import           Geometry.TwoD.Types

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
--   trails of the path, and crossings between distinct segments within
--   each trail.  For within-trail intersections only pairs with
--   @'piSegA' < 'piSegB'@ are reported, and the shared-endpoint touch
--   of consecutive segments (including a loop's closing wrap-around)
--   is excluded; see the note on the exclusion window below.
--
--   Intersections of a segment with itself (a single self-looping
--   cubic) are not reported.
pathSelfIntersections
  :: (HasEps n, OrderedField n)
  => Path V2 n -> [PathIntersection n]
pathSelfIntersections = pathSelfIntersections' eps

-- | Like 'pathSelfIntersections', with an explicit tolerance.
pathSelfIntersections' :: OrderedField n => n -> Path V2 n -> [PathIntersection n]
pathSelfIntersections' e path = concatMap go (zip [0..] trailInfos)
  where
    trailInfos = [ (has _LocLoop t, fixTrail t) | t <- toListOf each path ]

    go (ti, (loop, segs)) =
         trailSelf ti loop segs
      ++ [ PathIntersection ti tj si sj ta tb p
         | (tj, (_, segs')) <- drop (ti + 1) (zip [0..] trailInfos)
         , (si, s1)         <- zip [0..] segs
         , (sj, s2)         <- zip [0..] segs'
         , s1 /= s2
         , (ta, tb, p)      <- segmentSegment e s1 s2
         ]

    trailSelf ti loop segs =
      [ PathIntersection ti ti si sj ta tb p
      | (si, s1)    <- zip [0..] segs
      , (sj, s2)    <- drop (si + 1) (zip [0..] segs)
      , s1 /= s2
      , (ta, tb, p) <- segmentSegment e s1 s2
      , not (sharedEndpointTouch (length segs) loop si sj ta tb)
      ]

    -- Consecutive segments of a trail always meet in a shared
    -- endpoint, which Bézier clipping reports as an intersection at
    -- parameters (1,0) (or (0,1) for a loop's closing wrap-around
    -- pair).  For a tangential contact, such as the join of a smooth
    -- curve, clipping only locates the parameters to about sqrt eps,
    -- so the exclusion window is sqrt eps rather than eps.
    w = sqrt e
    sharedEndpointTouch m loop si sj ta tb
      | sj == si + 1                   , ta > 1 - w, tb < w     = True
      | loop && si == 0 && sj == m - 1 , ta < w    , tb > 1 - w = True
      | otherwise                                               = False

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
