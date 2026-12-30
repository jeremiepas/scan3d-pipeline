-- | Tests of the reconstruction runner.
module Scan3D.ReconstructSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.Reconstruct
import Test.Hspec

-- | The sub-command of each argument vector of a stage.
subcommands :: Mapper -> Stage -> [Text]
subcommands m s = [c | (_ : c : _) <- stageCommands m "/w" s]

-- | The stage command table.
spec :: Spec
spec = describe "stageCommands" $ do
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
