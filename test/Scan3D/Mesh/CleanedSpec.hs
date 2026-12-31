-- | Tests of the 'CleanedMesh' record and its writer and reader on @\<work\>/cleaned-mesh.txt@: the
-- round-trip of the record (pure and on disk) and the refusals of a missing field, a non-positive
-- factor or an unknown unit.
module Scan3D.Mesh.CleanedSpec (spec) where

import Control.Exception (bracket)
import Data.Text qualified as T
import Scan3D.Mesh
import Scan3D.Mesh.Scale (Unit (..))
import System.Directory (getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import Test.Hspec

-- | The record of the scenario: a factor of 0.1 / 0.73, in metres.
scenario :: CleanedMesh
scenario = CleanedMesh "/work/clean.ply" (0.1 / 0.73) Metres

-- | Run an action on a temporary work directory, removed afterwards.
withTmp :: (FilePath -> IO a) -> IO a
withTmp act = bracket setup teardown act
  where
    setup = do
      tmp <- getTemporaryDirectory
      let work = tmp </> "scan3d-cleaned-spec"
      removePathForcibly work
      pure work
    teardown = removePathForcibly

-- | The round-trip of the record, pure and on disk.
roundTrips :: Spec
roundTrips = describe "encodeCleaned / decodeCleaned" $ do
  it "round-trips the record of the scenario" $
    decodeCleaned (encodeCleaned scenario) `shouldBe` Right scenario
  it "round-trips a factor of 1" $
    let cm = CleanedMesh "/work/clean.ply" 1 Metres
    in decodeCleaned (encodeCleaned cm) `shouldBe` Right cm
  it "round-trips a path with spaces" $
    let cm = CleanedMesh "/my dir/clean mesh.ply" (0.1 / 0.73) Metres
    in decodeCleaned (encodeCleaned cm) `shouldBe` Right cm
  it "writes <work>/cleaned-mesh.txt and reads the same record back" $
    withTmp $ \work -> do
      file <- writeCleaned work scenario
      file `shouldBe` (work </> cleanedFile)
      readCleaned work `shouldReturn` Right scenario

-- | The refusals of 'decodeCleaned'.
refusals :: Spec
refusals = describe "decodeCleaned refuses" $ do
  it "a text missing the unit" $
    decodeCleaned ("mesh " <> scenarioPath <> "scale 0.5") `shouldSatisfy` either (const True) (const False)
  it "a factor of 0" $
    decodeCleaned ("mesh " <> scenarioPath <> "scale 0\nunit m") `shouldSatisfy` either (const True) (const False)
  it "an unknown unit" $
    decodeCleaned ("mesh " <> scenarioPath <> "scale 0.5\nunit px") `shouldSatisfy` either (const True) (const False)
  where
    scenarioPath = T.pack "/work/clean.ply\n"

-- | The whole spec.
spec :: Spec
spec = roundTrips >> refusals
