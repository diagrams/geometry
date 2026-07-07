-----------------------------------------------------------------------------
-- |
-- Module      :  Geometry.Tangent
-- Copyright   :  (c) 2013-2017 diagrams team (see LICENSE)
-- License     :  BSD-style (see LICENSE)
-- Maintainer  :  diagrams-discuss@googlegroups.com
--
-- Compatibility re-export of the tangent and normal API, which lives
-- in "Geometry.Parametric" (diagrams 1.x had a separate
-- @Diagrams.Tangent@ module).
--
-----------------------------------------------------------------------------
module Geometry.Tangent
  ( -- ** Tangents
    Tangential (..)
  , TangentEndValues (..)

    -- ** Normals
  , normalAtParam
  , normalAtStart
  , normalAtEnd
  ) where

import           Geometry.Parametric
