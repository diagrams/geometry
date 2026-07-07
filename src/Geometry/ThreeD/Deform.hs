-----------------------------------------------------------------------------
-- |
-- Module      :  Geometry.ThreeD.Deform
-- Copyright   :  (c) 2015-2017 diagrams team (see LICENSE)
-- License     :  BSD-style (see LICENSE)
-- Maintainer  :  diagrams-discuss@googlegroups.com
--
-- TODO(docs, human): describe the projection deformations along the x,
-- y and z axes.
--
-----------------------------------------------------------------------------

module Geometry.ThreeD.Deform
  ( parallelX0, perspectiveX1, facingX
  , parallelY0, perspectiveY1, facingY
  , parallelZ0, perspectiveZ1, facingZ
  ) where

import           Control.Lens

import           Geometry.Deform
import           Geometry.TwoD.Deform

import           Linear.V3
import           Linear.Vector

-- | The parallel projection onto the plane z=0
parallelZ0 :: (R3 v, Num n) => Deformation v v n
parallelZ0 = Deformation (_z .~ 0)

-- | The perspective division onto the plane z=1 along lines going
--   through the origin.
perspectiveZ1 :: (R3 v, Functor v, Fractional n) => Deformation v v n
perspectiveZ1 = Deformation $ \p -> p ^/ (p ^. _z)

facingZ :: (R3 v, Functor v, Fractional n) => Deformation v v n
facingZ = Deformation $
  \p -> let z = p ^. _z
        in  p ^/ z & _z .~ z
