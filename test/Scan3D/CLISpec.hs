-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | Tests of the sub-command parser of @scan3d@.
module Scan3D.CLISpec (spec) where

import Control.Exception (bracket)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (isSuffixOf)
import Data.Text qualified as T
import Scan3D.CLI
import Scan3D.Frames (Frame (..), FrameSet (..), readFrameSet, writeFrameSet)
import Scan3D.Granulometry (SizeDistribution (..), readSizeDistribution)
import Scan3D.Mesh (CleanedMesh (..), writeCleaned)
import Scan3D.Mesh.Scale (Unit (Metres))
import Scan3D.Reconstruct (Reconstruction (..), readReconstruction)
import System.Directory
  ( createDirectoryIfMissing, getPermissions, getTemporaryDirectory, removeDirectoryRecursive, removePathForcibly
  , setOwnerExecutable, setPermissions
  )
import System.Environment (getEnv, setEnv)
import System.Process (getCurrentPid)
import System.Process.Argv (End (..), Result (..), run)
import Test.Hspec

-- | The scenarios of the requirement "Sub-command dispatch".
spec :: Spec
spec = parseSpec >> scanSpec >> framesSpec >> reconstructSpec >> granulometrySpec

-- | The optional @granulometry@ sub-command: it is parsed, it is off in the @scan@ chain, and it reports
-- D10, D50 and D90 of the grains a stub segmentation tool prints.
granulometrySpec :: Spec
granulometrySpec = describe "granulometry sub-command" $ do
  it "is parsed with a working directory and is not a stage of scan" $ do
    parseCommand ["granulometry", "w"] `shouldBe` Right (CmdGranulometry "w")
    parseCommand ["granulometry"] `shouldBe` Left (BadArguments "granulometry")
    length scanPlan `shouldBe` 5
  it "reports D10, D50 and D90 and writes the distribution" $
    bracket setup teardown $ \(root, work, _) -> do
      _ <- writeCleaned work (CleanedMesh (root ++ "/mesh.ply") 1 Metres)
      runGranulometry work >>= \case
        Left e -> expectationFailure (T.unpack e)
        Right report -> do
          report `shouldSatisfy` T.isInfixOf "3 grains"
          report `shouldSatisfy` T.isInfixOf "D10"
          report `shouldSatisfy` T.isInfixOf "D50"
          report `shouldSatisfy` T.isInfixOf "D90"
      readSizeDistribution (work ++ "/" ++ distributionFile) >>= \case
        Left e -> expectationFailure e
        Right d -> sdD50 d `shouldSatisfy` (\x -> abs (x - 24 ** (1 / 3)) < 1e-9)
  it "fails when there is no cleaned-mesh record" $
    bracket setup teardown $ \(_, work, _) ->
      runGranulometry (work ++ "/missing") >>= (`shouldSatisfy` either (const True) (const False))
  it "returns a Left, not an exception, when the distribution cannot be written" $
    bracket setup teardown $ \(root, work, _) -> do
      _ <- writeCleaned work (CleanedMesh (root ++ "/mesh.ply") 1 Metres)
      createDirectoryIfMissing True (work ++ "/" ++ distributionFile)
      runGranulometry work >>= \case
        Left e -> e `shouldSatisfy` T.isInfixOf "cannot write the size distribution"
        Right r -> expectationFailure (T.unpack r)
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-cli-grains-spec-" ++ show pid
          tool = root ++ "/scan3d-grains"
      removePathForcibly root
      createDirectoryIfMissing True (root ++ "/work")
      writeFile tool (unlines ["#!/bin/sh", "printf '2 3 4\\n2 3 4\\n2 3 4\\n'"])
      p <- getPermissions tool
      setPermissions tool (setOwnerExecutable True p)
      oldPath <- getEnv "PATH"
      setEnv "PATH" (root ++ ":" ++ oldPath)
      pure (root, root ++ "/work", oldPath)
    teardown (root, _, oldPath) = setEnv "PATH" oldPath >> removePathForcibly root

-- | The @frames@ sub-command: it writes the frame set and reports the kept and dropped counts.
framesSpec :: Spec
framesSpec = describe "runFrames" $ do
  let scratch name =
        bracket
          ( do
              tmp <- getTemporaryDirectory
              pid <- getCurrentPid
              let d = tmp <> "/scan3d-cli-frames-" <> show pid <> "-" <> name
              createDirectoryIfMissing True d
              pure d
          )
          removeDirectoryRecursive
  it "writes the frame set and reports the kept and dropped counts" $ scratch "ok" $ \dir -> do
    let file = dir <> "/fixture.mp4"
    made <-
      run
        [ "ffmpeg", "-v", "error", "-y", "-f", "lavfi", "-i", "testsrc=duration=10:size=640x480:rate=30"
        , "-c:v", "mpeg4", "-pix_fmt", "yuv420p", T.pack file
        ]
    fmap resultEnd made `shouldBe` Right (Exited 0)
    r <- runFrames file (dir <> "/work")
    readFrameSet (dir <> "/work") >>= \case
      Left e -> expectationFailure e
      Right (FrameSet fs d) -> do
        fs `shouldNotBe` []
        r `shouldBe` Right ("kept " <> T.pack (show (length fs)) <> " frames, dropped " <> T.pack (show d)
                              <> "; frame set written to " <> T.pack (dir <> "/work/frames.json"))
  it "fails naming a missing video" $ scratch "missing" $ \dir -> do
    r <- runFrames (dir <> "/absent.mp4") (dir <> "/work")
    either id (const "") r `shouldSatisfy` T.isInfixOf (T.pack (dir <> "/absent.mp4"))

-- | The @reconstruct@ sub-command, with a stub @colmap@ first on @PATH@: it writes the
-- reconstruction and reports the mesh path.
reconstructSpec :: Spec
reconstructSpec = describe "runReconstruct" $ do
  it "writes the reconstruction and reports the mesh path" $
    bracket
      ( do
          tmp <- getTemporaryDirectory
          pid <- getCurrentPid
          let d = tmp <> "/scan3d-cli-reconstruct-" <> show pid
          createDirectoryIfMissing True (d <> "/bin")
          createDirectoryIfMissing True (d <> "/work")
          pure d
      )
      removeDirectoryRecursive
      $ \dir -> do
        let stub = dir <> "/bin/colmap"
            work = dir <> "/work"
        writeFile stub $
          unlines
            [ "#!/bin/sh"
            , "case \"$1\" in"
            , "  mapper) mkdir -p " <> work <> "/sparse/0; : > " <> work <> "/sparse/0/images.bin ;;"
            , "  poisson_mesher) mkdir -p " <> work <> "/dense; : > " <> work <> "/dense/meshed-poisson.ply ;;"
            , "esac"
            , "exit 0"
            ]
        getPermissions stub >>= setPermissions stub . setOwnerExecutable True
        _ <- writeFrameSet work (FrameSet [Frame "a.png" 0 1.0] 0)
        r <-
          bracket
            (getEnv "PATH" >>= \old -> setEnv "PATH" (dir <> "/bin:" <> old) >> pure old)
            (setEnv "PATH")
            (const (runReconstruct work))
        readReconstruction work >>= \case
          Left e -> expectationFailure e
          Right rec' -> do
            r `shouldBe` Right ("mesh: " <> T.pack (reconMesh rec') <> "; reconstruction written to " <> T.pack (work <> "/reconstruction.json"))
            reconMesh rec' `shouldSatisfy` ("meshed-poisson.ply" `isSuffixOf`)
  it "fails naming a missing frame set" $ do
    tmp <- getTemporaryDirectory
    r <- runReconstruct (tmp <> "/scan3d-cli-no-such-dir")
    either id (const "") r `shouldSatisfy` T.isInfixOf "frame set"

-- | The requirement "scan MUST run the full chain in order".
scanSpec :: Spec
scanSpec = describe "runScan" $ do
  let trace failAt = do
        ref <- newIORef []
        r <- runScan $ \st -> do
          modifyIORef ref (st :)
          pure (if Just st == failAt then Left "boom" else Right ())
        (,) r . reverse <$> readIORef ref
  it "lists the five stages once, in order" $
    scanPlan `shouldBe` [StageProbe, StageFrames, StageReconstruct, StageClean, StageOpenScad]
  it "calls every stub in order when none fails" $ do
    (r, t) <- trace Nothing
    r `shouldBe` Right ()
    t `shouldBe` scanPlan
  it "stops at the first failing stage" $
    mapM_
      ( \(k, st) -> do
          (r, t) <- trace (Just st)
          r `shouldBe` Left (st, "boom")
          t `shouldBe` take (k + 1) scanPlan
      )
      (zip [0 ..] scanPlan)

-- | The parser scenarios.
parseSpec :: Spec
parseSpec = describe "parseCommand" $ do
  it "refuses an unknown sub-command, naming it and listing the valid ones" $ do
    let r = parseCommand ["bogus"]
    r `shouldBe` Left (UnknownCommand "bogus" validCommands)
    either renderCliError (const "") r `shouldSatisfy` \t ->
      "bogus" `T.isInfixOf` t && all (`T.isInfixOf` t) ["probe", "frames", "reconstruct", "clean", "openscad", "scan"]
  it "is case-sensitive" $
    parseCommand ["Probe"] `shouldBe` Left (UnknownCommand "Probe" validCommands)
  it "refuses an empty argument list" $
    parseCommand [] `shouldBe` Left (MissingCommand validCommands)
  it "accepts probe with a path" $
    parseCommand ["probe", "a.mp4"] `shouldBe` Right (CmdProbe "a.mp4")
  it "accepts each other sub-command with a valid argument vector" $ do
    parseCommand ["frames", "a.mp4", "w"] `shouldBe` Right (CmdFrames "a.mp4" "w")
    parseCommand ["reconstruct", "w"] `shouldBe` Right (CmdReconstruct "w")
    parseCommand ["clean", "w"] `shouldBe` Right (CmdClean "w")
    parseCommand ["openscad", "w"] `shouldBe` Right (CmdOpenScad "w")
    parseCommand ["scan", "a.mp4", "w"] `shouldBe` Right (CmdScan "a.mp4" "w")
  it "refuses a known sub-command with the wrong arguments" $ do
    parseCommand ["scan", "a.mp4"] `shouldBe` Left (BadArguments "scan")
    parseCommand ["clean"] `shouldBe` Left (BadArguments "clean")
  it "shows the usage of a sub-command with the wrong arguments" $
    renderCliError (BadArguments "scan") `shouldSatisfy` T.isInfixOf "scan VIDEO WORKDIR"
  it "refuses probe without a path or with an extra one" $ do
    parseCommand ["probe"] `shouldBe` Left (BadArguments "probe")
    parseCommand ["probe", "a.mp4", "extra"] `shouldBe` Left (BadArguments "probe")
