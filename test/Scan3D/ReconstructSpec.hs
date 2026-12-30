-- | Tests of the reconstruction runner.
module Scan3D.ReconstructSpec (spec) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.Frames (Frame (..), FrameSet (..))
import Scan3D.Reconstruct
import System.Directory
  ( createDirectoryIfMissing, doesFileExist, getPermissions, getTemporaryDirectory
  , removePathForcibly, setOwnerExecutable, setPermissions
  )
import System.Environment (getEnv, setEnv)
import Test.Hspec

-- | A one-frame set: enough for 'reconstruct' to run.
oneFrame :: FrameSet
oneFrame = FrameSet [Frame "a.png" 0 1.0] 0

-- | Run an action with a fresh working directory and a stub @colmap@ first on @PATH@. The stub
-- appends its sub-command to a log file, and exits 1 on the sub-command named by @STUB_FAIL@.
withStub :: (FilePath -> FilePath -> IO a) -> IO a
withStub act = do
  tmp <- getTemporaryDirectory
  let root = tmp ++ "/scan3d-reconstruct-spec"
      bin = root ++ "/bin"
      work = root ++ "/work"
      logf = root ++ "/log"
  removePathForcibly root
  createDirectoryIfMissing True bin
  createDirectoryIfMissing True work
  writeFile logf ""
  let stub = bin ++ "/colmap"
  writeFile stub $
    unlines
      [ "#!/bin/sh"
      , "echo \"$1\" >> " ++ logf
      , "[ \"$1\" = \"$STUB_FAIL\" ] && exit 1"
      , "exit 0"
      ]
  getPermissions stub >>= setPermissions stub . setOwnerExecutable True
  oldPath <- getEnv "PATH"
  setEnv "PATH" (bin ++ ":" ++ oldPath)
  setEnv "STUB_FAIL" ""
  r <- act work logf
  setEnv "PATH" oldPath
  removePathForcibly root
  pure r

-- | The sub-commands the stub has seen.
seen :: FilePath -> IO [String]
seen logf = lines <$> readFile logf

-- | The path of a stage marker in a working directory.
markerAt :: FilePath -> Stage -> FilePath
markerAt work s = work ++ "/" ++ markerDir ++ "/" ++ markerName s

-- | Idempotence of the stages, against a stub @colmap@.
idempotenceSpec :: Spec
idempotenceSpec = describe "reconstruct idempotence" $ do
  it "a second run skips feature extraction" $
    withStub $ \work logf -> do
      createDirectoryIfMissing True (work ++ "/" ++ markerDir)
      writeFile (markerAt work FeatureExtraction) ""
      r <- reconstruct Incremental work oneFrame
      r `shouldSatisfy` either (const False) (const True)
      cmds <- seen logf
      cmds `shouldNotContain` ["feature_extractor"]
      cmds `shouldBe` ["exhaustive_matcher", "mapper", "image_undistorter", "patch_match_stereo", "stereo_fusion", "poisson_mesher"]
  it "a finished run is skipped entirely on the next run" $
    withStub $ \work logf -> do
      _ <- reconstruct Incremental work oneFrame
      first <- seen logf
      length first `shouldBe` 7
      forM_ allStages $ \s -> doesFileExist (markerAt work s) `shouldReturn` True
      writeFile logf ""
      r <- reconstruct Incremental work oneFrame
      r `shouldSatisfy` either (const False) (const True)
      seen logf `shouldReturn` []
  it "a failed stage writes no marker and a retry resumes there" $
    withStub $ \work logf -> do
      setEnv "STUB_FAIL" "mapper"
      r <- reconstruct Incremental work oneFrame
      r `shouldSatisfy` either (\case StageFailed _ Mapping _ -> True; _ -> False) (const False)
      doesFileExist (markerAt work Matching) `shouldReturn` True
      doesFileExist (markerAt work Mapping) `shouldReturn` False
      writeFile logf ""
      setEnv "STUB_FAIL" ""
      _ <- reconstruct Incremental work oneFrame
      take 1 <$> seen logf `shouldReturn` ["mapper"]

-- | The sub-command of each argument vector of a stage.
subcommands :: Mapper -> Stage -> [Text]
subcommands m s = [c | (_ : c : _) <- stageCommands m "/w" s]

-- | The stage command table.
spec :: Spec
spec = idempotenceSpec >> stageCommandsSpec >> recordSpec

-- | The 'Reconstruction' record and its writer.
recordSpec :: Spec
recordSpec = describe "Reconstruction record" $ do
  it "round-trips through writeReconstruction and readReconstruction" $
    withStub $ \work _ -> do
      Right r <- reconstruct Incremental work oneFrame
      file <- writeReconstruction work r
      doesFileExist file `shouldReturn` True
      readReconstruction work `shouldReturn` Right r
  it "reports a missing file" $
    withStub $ \work _ ->
      readReconstruction work >>= (`shouldSatisfy` either (const True) (const False))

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
  it "names a distinct marker per stage" $ do
    let names = map markerName allStages
    length names `shouldBe` 6
    all (\n -> length (filter (== n) names) == 1) names `shouldBe` True
  it "names the stage and the tool in a failure" $
    describeStageFailure Incremental Mapping (CauseExited 1)
      `shouldSatisfy` (\t -> "mapping" `T.isInfixOf` t && "colmap" `T.isInfixOf` t)
  it "names the stage and colmap for every stage, mapper and cause" $
    forM_ [(m, s, c) | m <- [Incremental, Global], s <- allStages, c <- [CauseExited 1, CauseTimedOut]] $ \(m, s, c) ->
      describeStageFailure m s c
        `shouldSatisfy` (\t -> stageLabel s `T.isInfixOf` t && "colmap" `T.isInfixOf` t)
  it "names global_mapper for a failed GLOMAP mapping" $
    describeStageFailure Global Mapping (CauseExited 1) `shouldSatisfy` T.isInfixOf "global_mapper"
  it "a mapping failure names the stage and colmap" $
    withStub $ \work _ -> do
      setEnv "STUB_FAIL" "mapper"
      r <- reconstruct Incremental work oneFrame
      case r of
        Left e ->
          renderReconstructError e
            `shouldSatisfy` (\t -> "mapping" `T.isInfixOf` t && "colmap" `T.isInfixOf` t)
        Right _ -> expectationFailure "expected a failure"
