-- | Tests of the reconstruction runner.
module Scan3D.ReconstructSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as B
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Scan3D.Frames (Frame (..), FrameSet (..))
import Scan3D.Reconstruct
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getPermissions, getTemporaryDirectory
  , removePathForcibly, setOwnerExecutable, setPermissions, withCurrentDirectory
  )
import System.Environment (getEnv, setEnv, unsetEnv)
import System.Process (getCurrentPid)
import System.Process.Argv (StartError (..))
import Test.Hspec

-- | A one-frame set whose image is in the working directory: enough for 'reconstruct' to run.
oneFrame :: FilePath -> FrameSet
oneFrame work = FrameSet [Frame (work ++ "/a.png") 0 1.0] 0

-- | Run an action with a fresh working directory and a stub @colmap@ first on @PATH@. The stub
-- appends its sub-command to a log file, writes the outputs the real tool writes for the
-- sub-commands that produce the ones 'reconstruct' returns, and exits 1 (with a line on stderr) on
-- the sub-command named by @STUB_FAIL@. Everything is restored when the action ends or fails.
withStub :: (FilePath -> FilePath -> IO a) -> IO a
withStub act =
  bracket setup teardown $ \(_, root) -> act (root ++ "/work") (root ++ "/log")
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-reconstruct-spec-" ++ show pid
          bin = root ++ "/bin"
          work = root ++ "/work"
          logf = root ++ "/log"
          stub = bin ++ "/colmap"
      removePathForcibly root
      createDirectoryIfMissing True bin
      createDirectoryIfMissing True work
      writeFile logf ""
      writeFile stub $
        unlines
          [ "#!/bin/sh"
          , "echo \"$1\" >> " ++ logf
          , "if [ \"$1\" = \"$STUB_FAIL\" ]; then echo \"stub: $1 failed\" >&2; exit 1; fi"
          , "case \"$1\" in"
          , "  mapper|global_mapper)"
          , "    mkdir -p " ++ work ++ "/sparse/0"
          , "    for f in cameras images points3D; do : > " ++ work ++ "/sparse/0/$f.bin; done ;;"
          , "  stereo_fusion) mkdir -p " ++ work ++ "/dense; : > " ++ work ++ "/dense/fused.ply ;;"
          , "  poisson_mesher) mkdir -p " ++ work ++ "/dense; : > " ++ work ++ "/dense/meshed-poisson.ply ;;"
          , "esac"
          , "exit 0"
          ]
      getPermissions stub >>= setPermissions stub . setOwnerExecutable True
      oldPath <- getEnv "PATH"
      setEnv "PATH" (bin ++ ":" ++ oldPath)
      unsetEnv "STUB_FAIL"
      pure (oldPath, root)
    teardown (oldPath, root) = do
      setEnv "PATH" oldPath
      unsetEnv "STUB_FAIL"
      removePathForcibly root

-- | The sub-commands the stub has seen.
seen :: FilePath -> IO [String]
seen logf = lines <$> readFile logf

-- | The path of a stage marker in a working directory.
markerAt :: FilePath -> Stage -> FilePath
markerAt work s = work ++ "/" ++ markerDir ++ "/" ++ markerName s

-- | Whether a result is a success.
isRight' :: Either a b -> Bool
isRight' = either (const False) (const True)

-- | The scenario "Frames are reconstructed to a mesh", against a stub that writes the outputs.
reconstructedSpec :: Spec
reconstructedSpec = describe "reconstruct outputs" $ do
  it "returns a Reconstruction with a mesh, a sparse cloud and camera poses" $
    withStub $ \work _ -> do
      Right r <- reconstruct Incremental work (oneFrame work)
      doesFileExist (reconMesh r) `shouldReturn` True
      doesDirectoryExist (reconSparse r) `shouldReturn` True
      doesFileExist (reconPoses r) `shouldReturn` True
      reconMesh r `shouldBe` work ++ "/dense/meshed-poisson.ply"
  it "fails with MissingOutput when every marker exists but the outputs do not" $
    withStub $ \work logf -> do
      createDirectoryIfMissing True (work ++ "/" ++ markerDir)
      forM_ allStages $ \s -> writeFile (markerAt work s) ""
      reconstruct Incremental work (oneFrame work)
        `shouldReturn` Left (MissingOutput Meshing (work ++ "/dense/meshed-poisson.ply"))
      seen logf `shouldReturn` []
  it "reports a missing sparse model against the mapping stage" $
    withStub $ \work _ -> do
      _ <- reconstruct Incremental work (oneFrame work)
      removePathForcibly (work ++ "/sparse/0/images.bin")
      reconstruct Incremental work (oneFrame work)
        `shouldReturn` Left (MissingOutput Mapping (work ++ "/sparse/0/images.bin"))
  it "refuses a frame that is not under the working directory" $
    withStub $ \work logf -> do
      reconstruct Incremental work (FrameSet [Frame "/elsewhere/a.png" 0 1.0] 0)
        `shouldReturn` Left (FrameOutsideDir "/elsewhere/a.png")
      reconstruct Incremental work (FrameSet [Frame "a.png" 0 1.0] 0)
        `shouldReturn` Left (FrameOutsideDir "a.png")
      seen logf `shouldReturn` []
  it "refuses a frame that climbs out of the working directory" $
    withStub $ \work logf -> do
      let bad = work ++ "/../elsewhere/a.png"
      reconstruct Incremental work (FrameSet [Frame bad 0 1.0] 0)
        `shouldReturn` Left (FrameOutsideDir bad)
      seen logf `shouldReturn` []
  it "accepts the working directory given as . with frames named as readFrameSet names them" $
    withStub $ \work _ -> do
      r1 <- withCurrentDirectory work (reconstruct Incremental "." (FrameSet [Frame "./a.png" 0 1.0] 0))
      isRight' r1 `shouldBe` True
      r2 <- withCurrentDirectory work (reconstruct Incremental "." (FrameSet [Frame "a.png" 0 1.0] 0))
      isRight' r2 `shouldBe` True
      TIO.readFile (work ++ "/.scan3d-reconstruct/images.txt") `shouldReturn` "a.png\n"
  it "accepts a relative working directory with a ./ prefix" $
    withStub $ \work _ -> do
      r <- withCurrentDirectory (work ++ "/..") (reconstruct Incremental "./work" (FrameSet [Frame "work/a.png" 0 1.0] 0))
      isRight' r `shouldBe` True
      TIO.readFile (work ++ "/.scan3d-reconstruct/images.txt") `shouldReturn` "a.png\n"
  it "lists the frames relative to the directory whichever way it is spelled" $
    withStub $ \work _ -> do
      r <- withCurrentDirectory (work ++ "/..") (reconstruct Incremental "work" (FrameSet [Frame "./work/a.png" 0 1.0] 0))
      isRight' r `shouldBe` True
      TIO.readFile (work ++ "/.scan3d-reconstruct/images.txt") `shouldReturn` "a.png\n"
  it "clears the markers from the missing output on, so a retry redoes the work" $
    withStub $ \work logf -> do
      _ <- reconstruct Incremental work (oneFrame work)
      removePathForcibly (work ++ "/sparse/0/images.bin")
      _ <- reconstruct Incremental work (oneFrame work)
      doesFileExist (markerAt work FeatureExtraction) `shouldReturn` True
      forM_ [Mapping ..] $ \s -> doesFileExist (markerAt work s) `shouldReturn` False
      writeFile logf ""
      Right _ <- reconstruct Incremental work (oneFrame work)
      seen logf `shouldReturn` ["mapper", "image_undistorter", "patch_match_stereo", "stereo_fusion", "poisson_mesher"]
  it "goes back to undistortion when the dense directory is missing" $
    withStub $ \work _ -> do
      _ <- reconstruct Incremental work (oneFrame work)
      removePathForcibly (work ++ "/dense")
      _ <- reconstruct Incremental work (oneFrame work)
      doesFileExist (markerAt work Mapping) `shouldReturn` True
      doesFileExist (markerAt work Undistortion) `shouldReturn` False
  it "lists only the frames of the set for feature extraction" $
    withStub $ \work _ -> do
      _ <- reconstruct Incremental work (oneFrame work)
      TIO.readFile (work ++ "/" ++ markerDir ++ "/images.txt") `shouldReturn` "a.png\n"
  it "a mapping failure carries the tail of stderr" $
    withStub $ \work _ -> do
      setEnv "STUB_FAIL" "mapper"
      Left e <- reconstruct Incremental work (oneFrame work)
      renderReconstructError e `shouldSatisfy` T.isInfixOf "stub: mapper failed"

-- | Stale results: a changed input discards what depends on it.
staleSpec :: Spec
staleSpec = describe "reconstruct with a changed input" $ do
  it "reruns every stage when the frame set changes" $
    withStub $ \work logf -> do
      _ <- reconstruct Incremental work (oneFrame work)
      writeFile logf ""
      r <- reconstruct Incremental work (FrameSet [Frame (work ++ "/b.png") 0 1.0] 0)
      r `shouldSatisfy` isRight'
      seen logf `shouldReturn` ["feature_extractor", "exhaustive_matcher", "mapper", "image_undistorter", "patch_match_stereo", "stereo_fusion", "poisson_mesher"]
  it "reruns from the mapping stage when the mapper changes" $
    withStub $ \work logf -> do
      _ <- reconstruct Incremental work (oneFrame work)
      writeFile logf ""
      r <- reconstruct Global work (oneFrame work)
      r `shouldSatisfy` isRight'
      seen logf `shouldReturn` ["global_mapper", "image_undistorter", "patch_match_stereo", "stereo_fusion", "poisson_mesher"]

-- | Idempotence of the stages, against a stub @colmap@.
idempotenceSpec :: Spec
idempotenceSpec = describe "reconstruct idempotence" $ do
  it "a second run skips feature extraction" $
    withStub $ \work logf -> do
      createDirectoryIfMissing True (work ++ "/" ++ markerDir)
      writeFile (markerAt work FeatureExtraction) ""
      r <- reconstruct Incremental work (oneFrame work)
      r `shouldSatisfy` isRight'
      cmds <- seen logf
      cmds `shouldNotContain` ["feature_extractor"]
      cmds `shouldBe` ["exhaustive_matcher", "mapper", "image_undistorter", "patch_match_stereo", "stereo_fusion", "poisson_mesher"]
  it "a finished run is skipped entirely on the next run" $
    withStub $ \work logf -> do
      _ <- reconstruct Incremental work (oneFrame work)
      first <- seen logf
      length first `shouldBe` 7
      forM_ allStages $ \s -> doesFileExist (markerAt work s) `shouldReturn` True
      writeFile logf ""
      r <- reconstruct Incremental work (oneFrame work)
      r `shouldSatisfy` isRight'
      seen logf `shouldReturn` []
  it "a failed stage writes no marker and a retry resumes there" $
    withStub $ \work logf -> do
      setEnv "STUB_FAIL" "mapper"
      r <- reconstruct Incremental work (oneFrame work)
      r `shouldSatisfy` either (\case StageFailed _ Mapping _ -> True; _ -> False) (const False)
      doesFileExist (markerAt work Matching) `shouldReturn` True
      doesFileExist (markerAt work Mapping) `shouldReturn` False
      writeFile logf ""
      unsetEnv "STUB_FAIL"
      _ <- reconstruct Incremental work (oneFrame work)
      take 1 <$> seen logf `shouldReturn` ["mapper"]

-- | The sub-command of each argument vector of a stage.
subcommands :: Mapper -> Stage -> [Text]
subcommands m s = [c | (_ : c : _) <- stageCommands m "/w" s]

-- | The whole spec: the runner, the pure parts and the record.
spec :: Spec
spec =
  reconstructedSpec >> staleSpec >> idempotenceSpec >> stageCommandsSpec >> pendingStagesSpec
    >> runStagesSpec >> failureSpec >> recordSpec

-- | The matrix of 'pendingStages', as proved in the Lean model.
pendingStagesSpec :: Spec
pendingStagesSpec = describe "pendingStages" $
  forM_
    [ ([], allStages)
    , (allStages, [])
    , ([FeatureExtraction], [Matching, Mapping, Undistortion, Dense, Meshing])
    , ([FeatureExtraction, Matching], [Mapping, Undistortion, Dense, Meshing])
    , ([Matching], [FeatureExtraction, Mapping, Undistortion, Dense, Meshing])
    ]
    $ \(done, todo) ->
      it ("plans " <> show todo <> " when " <> show done <> " are done") $
        pendingStages done `shouldBe` todo

-- | The matrix of 'runStages', replayed with a scripted stage runner that records its marks.
runStagesSpec :: Spec
runStagesSpec = describe "runStages" $ do
  let run' failOn plan = do
        marks <- newIORef []
        r <-
          runStages
            (\s -> pure (if Just s == failOn then Left ("boom" :: String) else Right ()))
            (\s -> modifyIORef marks (s :))
            plan
        logged <- reverse <$> readIORef marks
        pure (r, logged)
  forM_
    [ ("marks every stage when all succeed", Nothing, allStages, (allStages, Nothing))
    , ("stops at mapping and marks the stages before", Just Mapping, allStages, ([FeatureExtraction, Matching], Just (Mapping, "boom")))
    , ("marks nothing when feature extraction fails", Just FeatureExtraction, allStages, ([], Just (FeatureExtraction, "boom")))
    , ("marks all but meshing when meshing fails", Just Meshing, allStages, (init allStages, Just (Meshing, "boom")))
    , ("resumes after feature extraction and fails at mapping", Just Mapping, pendingStages [FeatureExtraction], ([Matching], Just (Mapping, "boom")))
    ]
    $ \(name, failOn, plan, expected) ->
      it name $ do
        (r, logged) <- run' failOn plan
        r `shouldBe` expected
        logged `shouldBe` fst expected
  it "plans the retry from the stage that failed" $ do
    (r, _) <- run' (Just Mapping) (pendingStages [FeatureExtraction])
    pendingStages ([FeatureExtraction] ++ fst r) `shouldBe` [Mapping, Undistortion, Dense, Meshing]

-- | The matrix of 'describeStageFailure': 2 mappers, 6 stages, 3 causes.
failureSpec :: Spec
failureSpec = describe "describeStageFailure" $ do
  it "names the stage and colmap for every mapper, stage and cause" $
    forM_ [(m, s, c) | m <- [Incremental, Global], s <- allStages, c <- causes] $ \(m, s, c) ->
      describeStageFailure m s c
        `shouldSatisfy` (\t -> stageLabel s `T.isInfixOf` t && "colmap" `T.isInfixOf` t)
  it "names global_mapper for a failed GLOMAP mapping" $
    forM_ causes $ \c -> describeStageFailure Global Mapping c `shouldSatisfy` T.isInfixOf "global_mapper"
  it "does not name global_mapper otherwise" $
    forM_ [(m, s, c) | (m, s) <- (Incremental, Mapping) : [(Global, s) | s <- allStages, s /= Mapping], c <- causes] $ \(m, s, c) ->
      describeStageFailure m s c `shouldSatisfy` (not . T.isInfixOf "global_mapper")
  it "appends the stderr tail to an exit code" $
    describeStageFailure Incremental Dense (CauseExited 1 "Dense stereo reconstruction requires CUDA")
      `shouldSatisfy` T.isInfixOf "requires CUDA"
  where
    causes = [CauseExited 1 "", CauseTimedOut, CauseStartError EmptyArgumentVector]

-- | The 'Reconstruction' record and its writer.
recordSpec :: Spec
recordSpec = describe "Reconstruction record" $ do
  it "round-trips through writeReconstruction and readReconstruction" $
    withStub $ \work _ -> do
      Right r <- reconstruct Incremental work (oneFrame work)
      file <- writeReconstruction work r
      doesFileExist file `shouldReturn` True
      readReconstruction work `shouldReturn` Right r
  it "reports a missing file" $ do
    tmp <- getTemporaryDirectory
    readReconstruction (tmp ++ "/scan3d-reconstruct-no-such-dir")
      >>= (`shouldSatisfy` either (const True) (const False))

-- | The stage command table.
stageCommandsSpec :: Spec
stageCommandsSpec = describe "stageCommands" $ do
  it "starts every command with colmap, as an argument vector and not a shell" $
    mapM_
      ( \(m, s) -> do
          stageCommands m "/w" s `shouldSatisfy` (not . null)
          mapM_
            ( \argv -> do
                take 1 argv `shouldBe` ["colmap"]
                length argv `shouldSatisfy` (> 1)
                argv `shouldSatisfy` all (`notElem` ["sh", "bash", "-c"])
            )
            (stageCommands m "/w" s)
      )
      [(m, s) | m <- [Incremental, Global], s <- allStages]
  it "uses the sub-commands of COLMAP 4.1.1" $ do
    map (subcommands Incremental) allStages
      `shouldBe` [ ["feature_extractor"], ["exhaustive_matcher"], ["mapper"], ["image_undistorter"]
                 , ["patch_match_stereo", "stereo_fusion"], ["poisson_mesher"] ]
    subcommands Global Mapping `shouldBe` ["global_mapper"]
  it "changes only the mapping stage for GLOMAP" $
    mapM_ (\s -> stageCommands Global "/w" s `shouldBe` stageCommands Incremental "/w" s) (filter (/= Mapping) allStages)
  it "restricts feature extraction to the image list" $
    concat (stageCommands Incremental "/w" FeatureExtraction) `shouldContain` ["--image_list_path"]
  it "picks the sparse model with the most registered images, the lowest number on a tie" $ do
    bestModel [("0", 2), ("1", 32)] `shouldBe` Just "1"
    bestModel [("0", 32), ("1", 32)] `shouldBe` Just "0"
    bestModel [("10", 5), ("2", 5), (".swap", 99)] `shouldBe` Just "2"
    bestModel [] `shouldBe` Nothing
  it "moves the largest sparse model to sparse/0, swapping it with the model that was there" $ do
    tmp <- getTemporaryDirectory
    pid <- getCurrentPid
    let sparse = tmp ++ "/scan3d-promote-" ++ show pid
        model :: String -> Int -> IO ()
        model n count = do
          createDirectoryIfMissing True (sparse ++ "/" ++ n)
          B.writeFile (sparse ++ "/" ++ n ++ "/images.bin") (B.pack (fromIntegral count : replicate 7 0) <> "rest")
    bracket (removePathForcibly sparse >> pure sparse) removePathForcibly $ \_ -> do
      model "0" 2
      model "1" 32
      modelImageCount (sparse ++ "/1") `shouldReturn` 32
      promoteLargestModel sparse
      modelImageCount (sparse ++ "/0") `shouldReturn` 32
      modelImageCount (sparse ++ "/1") `shouldReturn` 2
      promoteLargestModel sparse
      modelImageCount (sparse ++ "/0") `shouldReturn` 32
  it "runs SIFT extraction and matching on the CPU, which needs no display" $ do
    concat (stageCommands Incremental "/w" FeatureExtraction) `shouldContain` ["--FeatureExtraction.use_gpu", "0"]
    concat (stageCommands Incremental "/w" Matching) `shouldContain` ["--FeatureMatching.use_gpu", "0"]
  it "names a distinct marker per stage" $ do
    let names = map markerName allStages
    length names `shouldBe` 6
    all (\n -> length (filter (== n) names) == 1) names `shouldBe` True
  it "a mapping failure names the stage and colmap" $
    withStub $ \work _ -> do
      setEnv "STUB_FAIL" "mapper"
      r <- reconstruct Incremental work (oneFrame work)
      case r of
        Left e ->
          renderReconstructError e
            `shouldSatisfy` (\t -> "mapping" `T.isInfixOf` t && "colmap" `T.isInfixOf` t)
        Right _ -> expectationFailure "expected a failure"
