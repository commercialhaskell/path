{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

module MODULE_NAME
  (coerceBetweenAbsRel
  ,coerceBetweenDirFile
  ) where

import PATH_MODULE
import Data.Coerce (coerce)

coerceBetweenAbsRel :: Path Abs Dir
coerceBetweenAbsRel = coerce [reldir|.|]

coerceBetweenDirFile :: Path Rel File
coerceBetweenDirFile = coerce [reldir|.|]
