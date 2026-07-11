{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE ViewPatterns          #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  Geometry.TwoD.Path.Boolean
-- Copyright   :  (c) 2026 diagrams team (see LICENSE)
-- License     :  BSD-style (see LICENSE)
-- Maintainer  :  diagrams-discuss@googlegroups.com
--
-- Set operations on paths.  As a side effect it removes overlapping
-- regions.  Since `Path` is `TrailLike`, you can use these operations
-- directly with any combinator which generates `Loop`s, like `circle`
-- or `fromSegments`.  `Line`s are discarded, only `Loop`s are
-- used. If you have several paths, you can combine them with `<>` first.
-- Use `toPath` if you want to convert a `Trail` or `Located` `Trail`
-- to a `Path`.  The `FillRule` argument determines how /insideness/
-- is calculated for the input.
--
-- This is a native implementation (split \/ classify \/ stitch); it
-- does not depend on the @cubicbezier@ package.
--
-- Current limitations (to be lifted in a later stage):
--
--   * individual loops must not intersect themselves;
--
--   * operand boundaries must not run along each other: coincident
--     boundary segments between the two operands are detected and
--     reported with an 'error' rather than producing wrong output.
--
-----------------------------------------------------------------------------

module Geometry.TwoD.Path.Boolean
  ( -- * Operations on Paths
    union, difference, intersection, exclusion
    -- * Operations on Paths with tolerance
  , union', difference', intersection', exclusion'
    -- * Operations on Loops
  , loopUnion, loopDifference
  , loopIntersection, loopExclusion
  ) where

import           Data.List                       (foldl', minimumBy,
                                                  sortBy)
import qualified Data.IntMap.Strict              as IM
import           Data.Maybe                      (mapMaybe)
import           Data.Ord                        (comparing)
import qualified Data.Sequence                   as Seq

import           Control.Lens                    (each, reversing, toListOf)

import           Geometry.Located
import           Geometry.Parametric
import           Geometry.Path
import           Geometry.Query                  (sample)
import           Geometry.Segment
import           Geometry.Space
import           Geometry.Trail
import           Geometry.TwoD.Path              (FillRule (..))
import           Geometry.TwoD.Path.Internal.DD  (crossSign)
import           Geometry.TwoD.Path.Intersection
import           Geometry.TwoD.Types

import           Linear.Affine
import           Linear.Metric
import           Linear.V2
import           Linear.Vector

------------------------------------------------------------------------
-- Public API (mirrors diagrams-contrib's Diagrams.TwoD.Path.Boolean)
------------------------------------------------------------------------

-- | Remove overlapping regions in the path.  If you have several
-- paths, combine them using `<>` first.
union :: (OrderedField n, Real n, HasEps n)
      => FillRule -> Path V2 n -> Path V2 n
union fill p = union' (defTol [p]) fill p

-- | Intersection of two paths.  First overlap is removed in the two
-- input arguments, then the intersection is calculated.
intersection :: (OrderedField n, Real n, HasEps n)
             => FillRule -> Path V2 n -> Path V2 n -> Path V2 n
intersection fill p1 p2 = intersection' (defTol [p1, p2]) fill p1 p2

-- | Difference of two paths.  First overlap is removed in the two
-- input arguments, then the difference is calculated.
difference :: (OrderedField n, Real n, HasEps n)
           => FillRule -> Path V2 n -> Path V2 n -> Path V2 n
difference fill p1 p2 = difference' (defTol [p1, p2]) fill p1 p2

-- | Exclusion (exclusive or) of two paths.  First overlap is removed in the two
-- input arguments, then the exclusion is calculated.
exclusion :: (OrderedField n, Real n, HasEps n)
          => FillRule -> Path V2 n -> Path V2 n -> Path V2 n
exclusion fill p1 p2 = exclusion' (defTol [p1, p2]) fill p1 p2

-- | Like `union`, but takes a tolerance parameter.
union' :: (OrderedField n, Real n)
       => n -> FillRule -> Path V2 n -> Path V2 n
union' tol fill = loops2path . loopUnion tol fill . path2loops

-- | Like `intersection`, but takes a tolerance parameter.
intersection' :: (OrderedField n, Real n)
              => n -> FillRule -> Path V2 n -> Path V2 n -> Path V2 n
intersection' tol fill p1 p2 =
  loops2path $ loopIntersection tol fill (path2loops p1) (path2loops p2)

-- | Like `difference`, but takes a tolerance parameter.
difference' :: (OrderedField n, Real n)
            => n -> FillRule -> Path V2 n -> Path V2 n -> Path V2 n
difference' tol fill p1 p2 =
  loops2path $ loopDifference tol fill (path2loops p1) (path2loops p2)

-- | Like `exclusion`, but takes a tolerance parameter.
exclusion' :: (OrderedField n, Real n)
           => n -> FillRule -> Path V2 n -> Path V2 n -> Path V2 n
exclusion' tol fill p1 p2 =
  loops2path $ loopExclusion tol fill (path2loops p1) (path2loops p2)

-- | Union of a list of loops.
loopUnion :: (OrderedField n, Real n)
          => n -> FillRule
          -> [Located (Loop V2 n)]
          -> [Located (Loop V2 n)]
loopUnion tol fill = regionize tol fill

-- | Intersection of loops.  The loops in both lists are first merged using `union`.
loopIntersection :: (OrderedField n, Real n)
                 => n -> FillRule
                 -> [Located (Loop V2 n)]
                 -> [Located (Loop V2 n)]
                 -> [Located (Loop V2 n)]
loopIntersection tol fill as bs =
  binaryOp tol (&&) (regionize tol fill as) (regionize tol fill bs)

-- | Difference between loops.  The loops in both lists are first merged using `union`.
loopDifference :: (OrderedField n, Real n)
               => n -> FillRule
               -> [Located (Loop V2 n)]
               -> [Located (Loop V2 n)]
               -> [Located (Loop V2 n)]
loopDifference tol fill as bs =
  binaryOp tol (\a b -> a && not b) (regionize tol fill as) (regionize tol fill bs)

-- | Exclusion (xor) of loops. The loops in both lists are first merged using `union`.
loopExclusion :: (OrderedField n, Real n)
              => n -> FillRule
              -> [Located (Loop V2 n)]
              -> [Located (Loop V2 n)]
              -> [Located (Loop V2 n)]
loopExclusion tol fill as bs =
     binaryOp tol (||) as' bs'
  ++ map (mapLoc reversing) (binaryOp tol (&&) as' bs')
  -- xor = union with the intersection reversed into holes; stitching
  -- the two boundaries separately avoids 4-valent stitch vertices.
  where
    as' = regionize tol fill as
    bs' = regionize tol fill bs

------------------------------------------------------------------------
-- Conversions and default tolerance
------------------------------------------------------------------------

path2loops :: Path V2 n -> [Located (Loop V2 n)]
path2loops = mapMaybe (located (withTrail (const Nothing) Just)) . toListOf each

loops2path :: [Located (Loop V2 n)] -> Path V2 n
loops2path = Path . Seq.fromList . map (mapLoc wrapLoop)

-- | Default tolerance: @'eps' * loopMax@, where @loopMax@ is the
--   largest absolute offset coordinate over all loops (with a floor of
--   1), following contrib's @loopMax * defaultTol@ convention.
defTol :: (HasEps n, Ord n, Num n) => [Path V2 n] -> n
defTol ps =
  eps * foldl' max 1 [ loopMax l | p <- ps, l <- path2loops p ]

segmentMax :: (Num n, Ord n) => Segment V2 n -> n
segmentMax (Linear (V2 a b)) = max (abs a) (abs b)
segmentMax (Cubic (V2 a b) (V2 c d) (V2 e f)) =
  maximum [abs a, abs b, abs c, abs d, abs e, abs f]

maxClosing :: (Num n, Ord n) => ClosingSegment V2 n -> n
maxClosing (CubicClosing (V2 a b) (V2 c d)) = maximum [abs a, abs b, abs c, abs d]
maxClosing LinearClosing                    = 0

loopMax :: (Num n, Ord n) => Located (Loop V2 n) -> n
loopMax (viewLoc -> (_, Loop line c)) =
  foldl' max (maxClosing c) (map segmentMax (toListOf segments line))

------------------------------------------------------------------------
-- Fill rules and loop orientation
------------------------------------------------------------------------

inRule :: FillRule -> Crossings -> Bool
inRule Winding (Crossings k) = k /= 0
inRule EvenOdd (Crossings k) = odd k

crossP :: Num n => P2 n -> P2 n -> n
crossP (P (V2 x0 y0)) (P (V2 x1 y1)) = x0 * y1 - y0 * x1

-- | Signed area contribution of one fixed segment (the integral
--   \( \tfrac12 \oint x\,dy - y\,dx \)); the sum over a closed loop is
--   the loop's signed area (positive = counter-clockwise).
segmentArea :: Fractional n => FixedSegment V2 n -> n
segmentArea (FLinear a b) = crossP a b / 2
segmentArea (FCubic b0 b1 b2 b3) =
    3 * (c b0 b1 + c b2 b3) / 10
  + 3 * (c b0 b2 + c b1 b2 + c b1 b3) / 20
  +     c b0 b3 / 20
  where c = crossP

loopSignedArea :: (OrderedField n, Real n) => Located (Trail V2 n) -> n
loopSignedArea = sum . map segmentArea . fixTrail

------------------------------------------------------------------------
-- The split / classify / stitch machinery
------------------------------------------------------------------------

-- A piece of a loop between two arrangement vertices, addressed by
-- snap-rounded vertex ids.  An uncut loop is a single piece with
-- @pcStart == pcEnd@ (a fresh vertex nothing else uses).
data PieceC n = PieceC
  { pcLoop  :: !Int
  , pcStart :: !Int
  , pcEnd   :: !Int
  , pcTrail :: Located (Trail V2 n)  -- an open (line) trail
  }

-- | Union of a loop soup by the given fill rule: returns the boundary
--   of the region { p | fill rule deems p inside }, as loops wound so
--   that the region is on the left of every loop (outer boundaries
--   counter-clockwise, holes clockwise); on the result, insideness is
--   fill-rule independent.  Loops may cross each other, but must be
--   individually simple.
regionize :: (OrderedField n, Real n)
          => n -> FillRule -> [Located (Loop V2 n)] -> [Located (Loop V2 n)]
regionize tol fill loops0
  | null trails = []
  | otherwise   = stitch (selectPieces memb pieces)
  where
    trails = [ mapLoc wrapLoop l | l <- loops0
             , numSegments (unLoc l) > (0 :: Int) ]
    signs  = map (signum . loopSignedArea) trails

    recs = checkCoincident tol
             [ (sa, sb)
             | (i, sa') <- zip [0 :: Int ..] (map fixTrail trails)
             , (j, sb') <- zip [0 ..] (map fixTrail trails)
             , i < j, sa <- sa', sb <- sb' ] $
           [ (piTrailA i, piTrailB i
             , segToTrailParam (trails !! piTrailA i) (piSegA i) (piParamA i)
             , segToTrailParam (trails !! piTrailB i) (piSegB i) (piParamB i)
             , piPoint i)
           | i <- pathSelfIntersections' tol (Path (Seq.fromList trails))
           , piTrailA i /= piTrailB i ]
           -- within-loop self-intersections are ignored (stage 3)

    pieces = splitSoup tol trails recs

    memb l pt = (side wl, side wr)
      where
        c = mconcat [ sample t pt | (j, t) <- zip [0 ..] trails, j /= l ]
        (wl, wr) | signs !! l > 0 = (1, 0)
                 | otherwise      = (0, -1)
        side w = inRule fill (c <> Crossings w)

-- | Binary boolean of two regionized loop sets (see 'regionize'):
--   pieces are kept where the combined membership differs across the
--   piece, oriented with the result region on the left.
binaryOp :: (OrderedField n, Real n)
         => n -> (Bool -> Bool -> Bool)
         -> [Located (Loop V2 n)] -> [Located (Loop V2 n)]
         -> [Located (Loop V2 n)]
binaryOp tol combine as bs
  | null trailsA = onEmpty combine False bs  -- inA = False everywhere
  | null trailsB = onEmpty (flip combine) False as
  | otherwise    = stitch (selectPieces memb pieces)
  where
    trailsA = map (mapLoc wrapLoop) as
    trailsB = map (mapLoc wrapLoop) bs
    nA      = length trailsA
    trails  = trailsA ++ trailsB
    signs   = map (signum . loopSignedArea) trails
    pathA   = loops2path as
    pathB   = loops2path bs

    recs = [ (i, nA + j, ti, tj, pt)
           | (i, j, ti, tj, pt) <- intersectionRecords tol trailsA trailsB ]

    pieces = splitSoup tol trails recs

    memb l pt
      | l < nA    = let o = isInsideWinding pathB pt
                    in  (combine (side wl) o, combine (side wr) o)
      | otherwise = let o = isInsideWinding pathA pt
                    in  (combine o (side wl), combine o (side wr))
      where
        others | l < nA    = [ t | (j, t) <- zip [0 ..] trailsA, j /= l ]
               | otherwise = [ t | (j, t) <- zip [nA ..] trailsB, j /= l ]
        c = mconcat [ sample t pt | t <- others ]
        (wl, wr) | signs !! l > 0 = (1, 0)
                 | otherwise      = (0, -1)
        side w = (c <> Crossings w) /= 0  -- operands are regionized

-- One operand is empty: the other operand's loops are kept or dropped
-- wholesale according to the combine function.
onEmpty :: (Bool -> Bool -> Bool)  -- (inOther, inThis) -> inResult
        -> Bool -> [Located (Loop V2 n)] -> [Located (Loop V2 n)]
onEmpty combine other ls
  | combine other True && not (combine other False) = ls
  | otherwise = []
  -- (regionized loops: no reversal case arises; \"kept iff inside
  -- flips across the boundary\" degenerates to the two cases above)

-- Intersection records between two lists of loop trails, with global
-- trail parameters.
intersectionRecords
  :: (OrderedField n, Real n)
  => n -> [Located (Trail V2 n)] -> [Located (Trail V2 n)]
  -> [(Int, Int, n, n, P2 n)]
intersectionRecords tol tas tbs =
  checkCoincident tol
    [ (sa, sb) | sa <- concatMap fixTrail tas, sb <- concatMap fixTrail tbs ]
    [ ( piTrailA i, piTrailB i
      , segToTrailParam (tas !! piTrailA i) (piSegA i) (piParamA i)
      , segToTrailParam (tbs !! piTrailB i) (piSegB i) (piParamB i)
      , piPoint i )
    | i <- pathIntersections' tol (Path (Seq.fromList tas))
                                  (Path (Seq.fromList tbs)) ]

-- Guard against coincident segment pairs before running the Bézier
-- clipper (which does not terminate on coincident cubics): a pair
-- whose endpoints and midpoint all agree within the snap radius (in
-- either orientation) is treated as a shared boundary, which is not
-- yet supported.
-- TODO(stage 3): shared-boundary pieces as a third classification
-- state instead of an error; also detect partial (sub-segment)
-- overlaps, which this endpoint+midpoint check misses.
checkCoincident
  :: (OrderedField n)
  => n -> [(FixedSegment V2 n, FixedSegment V2 n)] -> a -> a
checkCoincident tol segPairs k
  | any coincident segPairs
  = error "Geometry.TwoD.Path.Boolean: coincident boundaries not yet supported"
  | otherwise = k
  where
    close p q = norm (p .-. q) < snapRadius tol
    coincident (sa, sb) =
         close (sa `atParam` 0.5) (sb `atParam` 0.5)
      && (  (close (sa `atParam` 0) (sb `atParam` 0) && close (sa `atParam` 1) (sb `atParam` 1))
         || (close (sa `atParam` 0) (sb `atParam` 1) && close (sa `atParam` 1) (sb `atParam` 0)) )

-- Snap radius for merging duplicate intersection reports across
-- operands: covers the ~|velocity| * tol scatter of Bézier-clipping
-- output for moderately sized inputs.  Distinct arrangement vertices
-- closer than this cannot be told apart (stage-3 territory).
snapRadius :: Num n => n -> n
snapRadius tol = 32 * tol

-- Split every loop of the soup at the recorded intersection
-- parameters, labelling piece endpoints with snap-rounded vertex ids.
-- Within a loop consecutive pieces share endpoint values exactly
-- ('splitTrailAt'); across operands endpoints are unified by
-- clustering the reported intersection points within 'snapRadius'
-- (and near-duplicate parameters within a param-space window).
splitSoup
  :: (OrderedField n, Real n)
  => n
  -> [Located (Trail V2 n)]
  -> [(Int, Int, n, n, P2 n)]   -- (loop i, loop j, global params, point)
  -> [PieceC n]
splitSoup tol trails recs = concat (zipWith perLoop [0 ..] trails)
  where
    nR   = length recs
    pts  = map (\(_, _, _, _, p) -> p) recs

    -- global-param clustering window; clipping locates parameters to
    -- about tol on each segment, i.e. tol/numSegments in trail params.
    pEps l = 32 * tol / fromIntegral (max 1 (numSegments (unLoc (trails !! l))))

    -- entries per loop: (global param, record index)
    entries l = sortBy (comparing fst) $
         [ (ti, k) | (k, (i, _, ti, _, _)) <- zip [0 ..] recs, i == l ]
      ++ [ (tj, k) | (k, (_, j, _, tj, _)) <- zip [0 ..] recs, j == l ]

    -- clusters of near-identical parameters on one loop
    clustersOf l = go (entries l)
      where
        go [] = []
        go ((q0, k0) : rest) =
          let (near, far) = span (\(q, _) -> q - q0 < pEps l) rest
          in  ((q0, k0) : near) : go far

    -- union-find over record indices: merge spatially close reports
    -- and reports clustered on the same parameter interval
    uf = foldl' link im0 (spatialPairs ++ paramPairs)
      where
        im0 = IM.fromList [ (k, k) | k <- [0 .. nR - 1] ]
        link m (a, b) =
          let ra = root m a; rb = root m b
          in  if ra == rb then m else IM.insert (max ra rb) (min ra rb) m
    root m k = case IM.lookup k m of
      Just p | p /= k -> root m p
      _               -> k
    vid k = root uf k

    spatialPairs =
      [ (a, b)
      | (a, pa) <- zip [0 ..] pts, (b, pb) <- zip [a + 1 ..] (drop (a + 1) pts)
      , norm (pa .-. pb) < snapRadius tol ]
    paramPairs =
      [ (k1, k2)
      | l <- [0 .. length trails - 1]
      , cl <- clustersOf l
      , ((_, k1), (_, k2)) <- zip cl (drop 1 cl) ]

    perLoop l t
      | null clusters = [ PieceC l w w (mapLoc cutTrail t) ]
      | otherwise     = case startV of
          Just v  -> zipWith3 (PieceC l) (v : vids) (vids ++ [v]) raw
          Nothing ->
            let rejoin = joinTrails (last raw) (head raw)
                mids   = init (drop 1 raw)
            in  PieceC l (last vids) (head vids) rejoin
              : zipWith3 (PieceC l) vids (drop 1 vids) mids
      where
        w        = nR + l  -- fresh vertex for an uncut loop
        clusters = [ (fst (mid cl), vid (snd (head cl))) | cl <- clustersOf l ]
        mid cl   = cl !! (length cl `div` 2)
        boundary = [ v | (q, v) <- clusters, q < pEps l || q > 1 - pEps l ]
        interior = [ (q, v) | (q, v) <- clusters, q >= pEps l, q <= 1 - pEps l ]
        startV   = case boundary of { (v : _) -> Just v; [] -> Nothing }
        vids     = map snd interior
        raw      = splitTrailAt t (map fst interior)

lineOf :: Num n => Located (Trail V2 n) -> Line V2 n
lineOf = withTrail id cutLoop . unLoc

joinTrails :: (OrderedField n)
           => Located (Trail V2 n) -> Located (Trail V2 n) -> Located (Trail V2 n)
joinTrails a b = wrapLine (lineOf a <> lineOf b) `at` loc a

-- Classify pieces by 3-point midpoint region sampling (majority vote
-- per side), keep those across which membership flips, oriented with
-- the region on the left.
selectPieces
  :: (OrderedField n, Real n)
  => (Int -> P2 n -> (Bool, Bool))  -- loop ix -> sample -> (left, right)
  -> [PieceC n]
  -> [PieceC n]
selectPieces memb = mapMaybe classify
  where
    classify pc
      | mL == mR  = Nothing
      | mR        = Just (reversePiece pc)  -- region on the right: flip
      | otherwise = Just pc
      where
        -- Golden-ratio sample parameters: irrational offsets keep the
        -- sample points away from the horizontal lines through segment
        -- junctions of symmetric (axis-aligned) inputs, where the
        -- crossings ray test is unreliable (a ray through an exact
        -- Bézier apex/junction can miscount).
        -- TODO(stage 3): make 'cubicCrossings' robust at tangent
        -- double roots instead.
        samples  = [ pcTrail pc `atParam` u
                   | u <- [0.2360679774997897, 0.6180339887498949
                          , 0.8541019662496845] ]
        votes    = map (memb (pcLoop pc)) samples
        mL       = majority (map fst votes)
        mR       = majority (map snd votes)
    majority bs = 2 * length (filter id bs) > length bs

reversePiece :: (OrderedField n) => PieceC n -> PieceC n
reversePiece (PieceC l s e t) = PieceC l e s (reversing t)

-- Stitch kept pieces into loops by walking the vertex ids; on
-- ambiguity (>= 4-valent vertices) take the leftmost turn.  Unclosed
-- remnants are dropped.
stitch :: (OrderedField n, Real n) => [PieceC n] -> [Located (Loop V2 n)]
stitch pieces0 = go (IM.fromList (zip [0 ..] pieces0))
  where
    go avail = case IM.minViewWithKey avail of
      Nothing            -> []
      Just ((_, p), av') -> walk av' (pcStart p) p [p]

    walk avail v0 cur chain
      | pcEnd cur == v0 = close chain : go avail
      | otherwise =
          case candidates of
            [] -> go avail  -- dead end; drop the chain
            cs -> let (k, nxt) = pick cs
                  in  walk (IM.delete k avail) v0 nxt (nxt : chain)
      where
        candidates = [ (k, p) | (k, p) <- IM.toList avail
                              , pcStart p == pcEnd cur ]
        pick [c] = c
        pick cs  = minimumBy (cwFrom (tangentAtEnd (unLoc (pcTrail cur)))) cs

    close chain =
      let ps = reverse chain
          ln = foldl' (\acc p -> acc <> lineOf (pcTrail p)) mempty ps
      in  mapLoc (glueLine . const ln) (pcTrail (head ps))

    -- clockwise-from-reversed-incoming ordering of outgoing pieces;
    -- the minimum is the leftmost turn (keeps the region boundary
    -- from self-crossing at 4-valent vertices).
    cwFrom u (_, p1) (_, p2) =
      compare (bucket w1) (bucket w2) <> ccw w1 w2
      where
        r  = negated u
        w1 = tangentAtStart (unLoc (pcTrail p1))
        w2 = tangentAtStart (unLoc (pcTrail p2))
        bucket w = case cross2Sign r w of
          LT -> 0 :: Int                         -- clockwise side of r
          EQ -> if r `dot` w < 0 then 1 else 3   -- straight on / U-turn
          GT -> 2                                -- counter-clockwise side
        ccw = cross2Sign

cross2Sign :: Real n => V2 n -> V2 n -> Ordering
cross2Sign (V2 ux uy) (V2 vx vy) =
  crossSign (realToFrac ux) (realToFrac uy) (realToFrac vx) (realToFrac vy)
