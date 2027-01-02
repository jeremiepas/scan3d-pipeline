-- | Tests of the grain segmentation: 'granulometry' against a stub segmentation tool on @PATH@ (the
-- real tool is not provided by this library, so a real mesh segmentation is not tested).
module Scan3D.GranulometrySpec (spec) where

import Control.Exception (bracket)
import Data.Text qualified as T
import Scan3D.Granulometry
import Scan3D.Mesh (CleanedMesh (..))
import Scan3D.Mesh.Scale (Unit (..))
import System.Directory
  ( createDirectoryIfMissing, getPermissions, getTemporaryDirectory, removePathForcibly
  , setOwnerExecutable, setPermissions
  )
import System.Environment (getEnv, setEnv)
import System.Process (getCurrentPid)
import Test.Hspec

-- | Run an action with a stub segmentation tool that prints the given text on @PATH@ and exits with 0.
withStub :: String -> IO a -> IO a
withStub = withStubExit (0 :: Int)

-- | Like 'withStub', with the given exit code.
withStubExit :: Int -> String -> IO a -> IO a
withStubExit code output act = bracket setup teardown (const act)
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-grains-spec-" ++ show pid
          tool = root ++ "/scan3d-grains"
      removePathForcibly root
      createDirectoryIfMissing True root
      writeFile (root ++ "/out") output
      writeFile tool (unlines ["#!/bin/sh", "cat \"" ++ root ++ "/out\"", "exit " ++ show code])
      p <- getPermissions tool
      setPermissions tool (setOwnerExecutable True p)
      oldPath <- getEnv "PATH"
      setEnv "PATH" (root ++ ":" ++ oldPath)
      pure (oldPath, root)
    teardown (oldPath, root) = setEnv "PATH" oldPath >> removePathForcibly root

-- | A @Left@ whose message holds every given fragment.
failsWith :: [String] -> Either T.Text a -> Bool
failsWith frags = either (\e -> all (\f -> T.pack f `T.isInfixOf` e) frags) (const False)

mesh :: CleanedMesh
mesh = CleanedMesh "/work/clean.ply" 1 Metres

-- | The whole spec.
spec :: Spec
spec = describe "granulometry" $ do
  it "returns one grain per pebble with a sieve diameter" $
    withStub "2 3 4\n2 3 4\n2 3 4\n" (granulometry mesh) >>= \case
      Left e -> expectationFailure (show e)
      Right gs -> do
        length gs `shouldBe` 3
        mapM_ (\g -> abs (grainDiameter g - 24 ** (1 / 3)) `shouldSatisfy` (< 1e-9)) gs
  it "refuses a line that is not three numbers, naming the tool and the line" $
    withStub "2 3\n" (granulometry mesh) >>= (`shouldSatisfy` failsWith ["scan3d-grains", "2 3"])
  it "refuses a grain with a non-positive axis, naming the tool and the line" $
    withStub "2 0 4\n" (granulometry mesh) >>= (`shouldSatisfy` failsWith ["scan3d-grains", "2 0 4", "NonPositiveAxis"])
  it "keeps an empty output as no grain" $
    withStub "" (granulometry mesh) >>= (`shouldBe` Right [])
  it "reports a tool that exits non-zero" $
    withStubExit 3 "" (granulometry mesh) >>= (`shouldSatisfy` failsWith ["scan3d-grains exited with 3"])
  it "gives a finite diameter to extreme finite axes" $
    fmap (\d -> abs (d - 1e200) <= 1e-9 * 1e200) (sieveDiameter (1e200, 1e200, 1e200)) `shouldBe` Right True
  it "gives a diameter of 4 to axes 2, 4, 8" $
    fmap (\d -> abs (d - 4) < 1e-9) (sieveDiameter (2, 4, 8)) `shouldBe` Right True
  it "names the first bad axis" $
    sieveDiameter (1, -1, 1) `shouldBe` Left (NonPositiveAxis B (-1))
  it "names axes A and C too" $ do
    sieveDiameter (0, 1, 1) `shouldBe` Left (NonPositiveAxis A 0)
    sieveDiameter (1, 1, -2) `shouldBe` Left (NonPositiveAxis C (-2))
  it "gives the side of a cube, whatever the order of the axes, and scales" $ do
    let close x = either (const False) (\d -> abs (d - x) <= 1e-9 * x)
    close 3 (sieveDiameter (3, 3, 3)) `shouldBe` True
    mapM_ (\ax -> close (24 ** (1 / 3)) (sieveDiameter ax) `shouldBe` True) [(2, 3, 4), (4, 2, 3), (3, 4, 2)]
    close 4000 (sieveDiameter (2000, 4000, 8000)) `shouldBe` True
  describe "size distribution" $ do
    let close x y = abs (x - y) <= 1e-9 * max 1 (abs y)
    it "gives D10, D50, D90 of the diameters 1..10 mm" $ do
      fmap (\d -> (close (sdD10 d) 1.9, close (sdD50 d) 5.5, close (sdD90 d) 9.1)) (sizeDistribution [1 .. 10])
        `shouldBe` Right (True, True, True)
      fmap (\d -> (close (sdD10 d) 1.9, close (sdD50 d) 5.5, close (sdD90 d) 9.1)) (sizeDistribution [10, 9 .. 1])
        `shouldBe` Right (True, True, True)
    it "handles the edge cases of the quantile" $ do
      fmap (\d -> (sdD10 d, sdD50 d, sdD90 d)) (sizeDistribution [7]) `shouldBe` Right (7, 7, 7)
      quantile 0.5 [1, 2, 3] `shouldBe` Right 2
      quantile 0 [1 .. 10] `shouldBe` Right 1
      quantile 1 [1 .. 10] `shouldBe` Right 10
      quantile 0.5 [] `shouldBe` Left NoGrains
      quantile 1.5 [1, 2] `shouldBe` Left (BadFraction 1.5)
    it "builds a sorted cumulative curve in (0, 1]" $ do
      cumulative [3, 1, 2] `shouldBe` [(1, 1 / 3), (2, 2 / 3), (3, 1)]
      cumulative [5, 5] `shouldBe` [(5, 0.5), (5, 1)]
      cumulative [] `shouldBe` []
      map snd (cumulative [1 .. 10]) `shouldSatisfy` (\fs -> and (zipWith close fs [0.1, 0.2 .. 1.0]))
    it "round-trips through its file" $ do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let file = tmp ++ "/scan3d-size-distribution-" ++ show pid ++ ".json"
      case sizeDistribution [4.2, 1, 3.3, 7.5, 0.1] of
        Left e -> expectationFailure (show e)
        Right d -> do
          writeSizeDistribution file d
          r <- readSizeDistribution file
          removePathForcibly file
          r `shouldBe` Right d
