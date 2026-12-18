module Main (main) where

import Test.Hspec (describe, hspec, it)
import Test.ShouldNotTypecheck (shouldNotTypecheck)
import qualified OsPathPosix
import qualified OsPathWindows
import qualified Posix
import qualified Windows

main :: IO ()
main = hspec $ do
  describe "Path.Posix" $ do
    it "cannot coerce between Abs and Rel" $
      shouldNotTypecheck Posix.coerceBetweenAbsRel
    it "cannot coerce between Dir and File" $
      shouldNotTypecheck Posix.coerceBetweenDirFile
  describe "Path.Windows" $ do
    it "cannot coerce between Abs and Rel" $
      shouldNotTypecheck Windows.coerceBetweenAbsRel
    it "cannot coerce between Dir and File" $
      shouldNotTypecheck Windows.coerceBetweenDirFile
  describe "OsPath.Posix" $ do
    it "cannot coerce between Abs and Rel" $
      shouldNotTypecheck OsPathPosix.coerceBetweenAbsRel
    it "cannot coerce between Dir and File" $
      shouldNotTypecheck OsPathPosix.coerceBetweenDirFile
  describe "OsPath.Windows" $ do
    it "cannot coerce between Abs and Rel" $
      shouldNotTypecheck OsPathWindows.coerceBetweenAbsRel
    it "cannot coerce between Dir and File" $
      shouldNotTypecheck OsPathWindows.coerceBetweenDirFile
