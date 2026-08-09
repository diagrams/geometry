{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  Geometry.TwoD.Path.Internal.DD
-- Copyright   :  (c) 2026 diagrams team (see LICENSE)
-- License     :  BSD-style (see LICENSE)
-- Maintainer  :  diagrams-discuss@googlegroups.com
--
-- INTERNAL.  Compensated ('Double'-'Double' and floating-point
-- expansion) arithmetic for exact sign predicates: error-free
-- transformations (Knuth two-sum, Dekker\/Veltkamp split and
-- two-product), double-double add\/mul, and exact signs of 2x2 and
-- 3x3 determinants (orientation \/ side-of-line tests) built on
-- Shewchuk-style nonoverlapping expansions.
--
-- The determinant sign predicates are /exact/ for 'Double' inputs: the
-- returned 'Ordering' is the sign of the determinant computed in exact
-- rational arithmetic, provided no intermediate product overflows or
-- underflows.  Inputs must be finite with pairwise products of
-- magnitude below ~1e300 and above ~1e-290 (or exactly zero) --
-- coordinate magnitudes in roughly [1e-140, 1e150] (or zero) are safe,
-- far beyond geometric use.
--
-- This module deliberately depends only on @base@ so the test suite
-- can recompile it directly.
--
-----------------------------------------------------------------------------

module Geometry.TwoD.Path.Internal.DD
  ( -- * Error-free transformations
    twoSum
  , fastTwoSum
  , split
  , twoProd

    -- * Double-double arithmetic
  , DD (..)
  , ddFromDouble
  , ddAdd
  , ddSub
  , ddNeg
  , ddMul
  , ddValue

    -- * Exact determinant signs
  , det2Sign
  , det3Sign
  , orient2Sign
  , crossSign
  ) where

------------------------------------------------------------------------
-- Error-free transformations
------------------------------------------------------------------------

-- | Knuth two-sum: @twoSum a b = (s, e)@ with @s = fl(a+b)@ and
--   @a + b = s + e@ exactly.
twoSum :: Double -> Double -> (Double, Double)
twoSum a b = (s, e)
  where
    !s  = a + b
    !bv = s - a
    !av = s - bv
    !e  = (a - av) + (b - bv)
{-# INLINE twoSum #-}

-- | Dekker fast-two-sum, requiring @|a| >= |b|@ (or @a == 0@):
--   @fastTwoSum a b = (s, e)@ with @a + b = s + e@ exactly.
fastTwoSum :: Double -> Double -> (Double, Double)
fastTwoSum a b = (s, e)
  where
    !s = a + b
    !e = b - (s - a)
{-# INLINE fastTwoSum #-}

-- | Veltkamp split: @split a = (hi, lo)@ with @a = hi + lo@ exactly,
--   each half representable in 26 bits.
split :: Double -> (Double, Double)
split a = (hi, lo)
  where
    !c  = 134217729 * a  -- 2^27 + 1
    !hi = c - (c - a)
    !lo = a - hi
{-# INLINE split #-}

-- | Dekker two-product: @twoProd a b = (p, e)@ with @p = fl(a*b)@ and
--   @a * b = p + e@ exactly (classic split-based version, no FMA).
twoProd :: Double -> Double -> (Double, Double)
twoProd a b = (p, e)
  where
    !p          = a * b
    (!ahi, !alo) = split a
    (!bhi, !blo) = split b
    !e = ((ahi * bhi - p) + ahi * blo + alo * bhi) + alo * blo
{-# INLINE twoProd #-}

------------------------------------------------------------------------
-- Double-double arithmetic
------------------------------------------------------------------------

-- | An unevaluated sum of two 'Double's, @ddHi + ddLo@, with
--   @|ddLo| <= ulp(ddHi)/2@.  Roughly 106 significant bits.
data DD = DD { ddHi :: {-# UNPACK #-} !Double
             , ddLo :: {-# UNPACK #-} !Double
             } deriving (Show, Eq)

ddFromDouble :: Double -> DD
ddFromDouble x = DD x 0
{-# INLINE ddFromDouble #-}

-- | The (rounded) value of a 'DD'.
ddValue :: DD -> Double
ddValue (DD hi lo) = hi + lo
{-# INLINE ddValue #-}

-- | Accurate double-double addition (Knuth two-sum on both components,
--   two renormalisation passes).
ddAdd :: DD -> DD -> DD
ddAdd (DD xhi xlo) (DD yhi ylo) = DD rhi rlo
  where
    (!s, !e)   = twoSum xhi yhi
    (!t, !f)   = twoSum xlo ylo
    !e'        = e + t
    (!s1, !e1) = fastTwoSum s e'
    !e2        = e1 + f
    (!rhi, !rlo) = fastTwoSum s1 e2

ddNeg :: DD -> DD
ddNeg (DD hi lo) = DD (negate hi) (negate lo)
{-# INLINE ddNeg #-}

ddSub :: DD -> DD -> DD
ddSub x y = ddAdd x (ddNeg y)
{-# INLINE ddSub #-}

-- | Double-double multiplication (relative error ~2^-104).
ddMul :: DD -> DD -> DD
ddMul (DD xhi xlo) (DD yhi ylo) = DD rhi rlo
  where
    (!p, !e) = twoProd xhi yhi
    !e'      = e + (xhi * ylo + xlo * yhi)
    (!rhi, !rlo) = fastTwoSum p e'

------------------------------------------------------------------------
-- Nonoverlapping expansions (Shewchuk)
------------------------------------------------------------------------

-- An expansion is a list of components in increasing order of
-- magnitude whose exact sum is the represented value.  Grow-expansion
-- adds a single Double to an expansion exactly.
growExpansion :: [Double] -> Double -> [Double]
growExpansion es b = go b es
  where
    go !q []     = [q]
    go !q (x:xs) = let (q', h) = twoSum q x in h : go q' xs

-- The sign of an expansion is the sign of its largest-magnitude
-- (last nonzero) component.
expansionSign :: [Double] -> Ordering
expansionSign es = case filter (/= 0) es of
  [] -> EQ
  xs -> compare (last xs) 0

-- Accumulate the exact two-product of a and b onto an expansion.
addProd :: [Double] -> Double -> Double -> [Double]
addProd es a b = growExpansion (growExpansion es e) p
  where (!p, !e) = twoProd a b

------------------------------------------------------------------------
-- Exact determinant signs
------------------------------------------------------------------------

-- | Exact sign of the 2x2 determinant
--
-- @
-- | a  b |
-- | c  d |  =  a*d - b*c
-- @
det2Sign :: Double -> Double -> Double -> Double -> Ordering
det2Sign a b c d =
  expansionSign (addProd (addProd [] a d) (negate b) c)

-- | Exact sign of the cross product @u × v@ of two vectors given by
--   components: @crossSign ux uy vx vy = sign (ux*vy - uy*vx)@.
crossSign :: Double -> Double -> Double -> Double -> Ordering
crossSign ux uy vx vy = det2Sign ux uy vx vy

-- | Exact sign of the 3x3 determinant
--
-- @
-- | a  b  c |
-- | d  e  f |
-- | g  h  i |
-- @
det3Sign :: Double -> Double -> Double
         -> Double -> Double -> Double
         -> Double -> Double -> Double -> Ordering
det3Sign a b c d e f g h i = expansionSign es
  where
    -- cofactor expansion; every term is a product of three Doubles,
    -- accumulated exactly as (x*y) exact-pair times z.
    es = foldl tri [] [ (a, e, i), (a, negate f, h)
                      , (negate b, d, i), (b, f, g)
                      , (c, d, h), (negate c, e, g) ]
    tri acc (x, y, z) =
      let (!p, !q) = twoProd x y
      in  addProd (addProd acc p z) q z

-- | Exact orientation of the triangle @(a, b, c)@: 'GT' if
--   counter-clockwise, 'LT' if clockwise, 'EQ' if the three points are
--   exactly collinear.  Also the side-of-line test: the side of the
--   directed line @a -> b@ on which @c@ lies ('GT' = left).
orient2Sign :: (Double, Double) -> (Double, Double) -> (Double, Double)
            -> Ordering
orient2Sign (ax, ay) (bx, by) (cx, cy) = expansionSign es
  where
    -- det [[ax,ay,1],[bx,by,1],[cx,cy,1]]
    --   = ax*by - ax*cy - bx*ay + bx*cy + cx*ay - cx*by
    es = foldl (\acc (x, y) -> addProd acc x y) []
           [ (ax, by), (ax, negate cy)
           , (negate bx, ay), (bx, cy)
           , (cx, ay), (negate cx, by) ]
