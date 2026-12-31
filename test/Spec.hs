module Main (main) where

import Test.Hspec
import Scan3D.OpenSCAD
import Scan3D.Mesh
import Scan3D.Mesh.Scale
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.FilePath ((</>))
import System.IO.Temp (createTempDirectory)
import Data.Either (fromRight, isLeft)

main :: IO ()
main = hspec $ do
  describe "scadString" $ do
    it "escapes a path correctly" $ do
      scadString "path\"name" `shouldBe` Right "\"path\\\"name\""
    it "escapes a path with spaces" $ do
      scadString "folder/space file.stl" `shouldBe` Right "\"folder/space file.stl\""
    it "returns an error on empty path" $ do
      scadString "" `shouldSatisfy` isLeft
    it "returns an error on control character" $ do
      scadString "\x01" `shouldSatisfy` isLeft

  describe "scadNumber" $ do
    it "formats integers correctly" $ do
      scadNumber 1.0 `shouldBe` Right "1"
      scadNumber 0.0 `shouldBe` Right "0"
    it "formats negative zero as 0" $ do
      scadNumber (-0.0) `shouldBe` Right "0"
    it "formats rational numbers correctly" $ do
      scadNumber (-12.5) `shouldBe` Right "-12.5"
      scadNumber 0.0005 `shouldBe` Right "0.0005"
    it "returns an error on NaN and Infinity" $ do
      scadNumber (0.0/0.0 :: Double) `shouldSatisfy` isLeft
      scadNumber (1.0/0.0 :: Double) `shouldSatisfy` isLeft

  describe "meshRef" $ do
    let mesh = CleanedMesh { cleanedMesh = "output/mesh.stl", cleanedScale = 1.0, cleanedUnit = Metres }
    it "returns relative path when inside .scad dir" $ do
      meshRef "output/model.scad" mesh `shouldBe` "mesh.stl"
    it "keeps the record path when outside .scad dir" $ do
      meshRef "out/model.scad" mesh `shouldBe` "output/mesh.stl"

  describe "renderScad" $ do
    let m = CleanedMesh { cleanedMesh = "path/mesh.stl", cleanedScale = 1.0, cleanedUnit = Millimetres }
        ref = "path/mesh.stl"
        expected = T.unlines ["// unit: millimetres"
                             ,"scale_factor = 1;"
                             ,"translate_offset = [0, 0, 0];"
                             ,"bbox_size = undef;"
                             ,"cut_z_min = undef;"
                             ,"cut_z_max = undef;"
                             ,"cut_extent = 1000;"
                             ,T.concat ["translate([0, 0, 0]) scale(1) import(", fromRight "" (scadString ref), ");"]
                             ]
    it "renders the scad file body correctly" $ do
      renderScad ref m `shouldBe` expected

  describe "exportOpenSCAD" $ do
    it "writes a parametric file for a millimetre mesh" $ do
      dir <- createTempDirectory "" "scad-test"
      let scadPath = dir </> "model.scad"
          mesh = CleanedMesh { cleanedMesh = "mesh/clean.stl", cleanedScale = 1.0, cleanedUnit = Millimetres }
      exportOpenSCAD mesh scadPath
      contents <- TIO.readFile scadPath
      let expected = T.unlines ["// unit: millimetres"
                               ,"scale_factor = 1;"
                               ,"translate_offset = [0, 0, 0];"
                               ,"bbox_size = undef;"
                               ,"cut_z_min = undef;"
                               ,"cut_z_max = undef;"
                               ,"cut_extent = 1000;"
                               ,T.concat ["translate([0, 0, 0]) scale(1) import(", fromRight "" (scadString "mesh/clean.stl"), ");"]
                               ]
      contents `shouldBe` expected
    it "exportOpenSCAD is deterministic" $ do
      dir <- createTempDirectory "" "scad-test-deterministic"
      let scadPath = dir </> "model.scad"
          mesh = CleanedMesh { cleanedMesh = "mesh/clean.stl", cleanedScale = 1.5, cleanedUnit = Millimetres }
      exportOpenSCAD mesh scadPath
      contents1 <- TIO.readFile scadPath
      exportOpenSCAD mesh scadPath
      contents2 <- TIO.readFile scadPath
      contents1 `shouldBe` contents2
