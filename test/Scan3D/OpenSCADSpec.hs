{-# LANGUAGE OverloadedStrings #-}

module Scan3D.OpenSCADSpec (spec) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Either (fromRight, isLeft)
import Test.Hspec
import Scan3D.Mesh
import Scan3D.Mesh.Scale
import Scan3D.OpenSCAD
import Scan3D.CLI (runOpenScad)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

-- The body of a generated @.scad@ file: apply the scale and the translate by the user-editable
-- parameter names, then import the mesh, and clip the result to the bounding box and the cutting
-- planes. Each clip is guarded by `if (!is_undef(…))`. It is the body that 'renderScad' emits (see
-- 'Scan3D.OpenSCAD.renderScad').
bodyOf :: FilePath -> T.Text
bodyOf ref =
  T.intercalate "\n"
    [ "difference()"
    , "{"
    , "  intersection()"
    , "  {"
    , "    translate(translate_offset) scale(scale_factor) import(" <> fromRight (T.pack ['"', '"']) (scadString ref) <> ");"
    , "    if (!is_undef(bbox_size)) cube(bbox_size, center = true);"
    , "  }"
    , "  if (!is_undef(cut_z_min)) translate([0, 0, cut_z_min - cut_extent / 2]) cube(cut_extent, center = true);"
    , "  if (!is_undef(cut_z_max)) translate([0, 0, cut_z_max + cut_extent / 2]) cube(cut_extent, center = true);"
    , "}"
    ]

-- The indices of the lines two rendered files differ on (the lines are in a fixed order).
diffLines :: T.Text -> T.Text -> [Int]
diffLines a b = [ i | (i, (x, y)) <- zip [0 :: Int ..] (zip (T.lines a) (T.lines b)), x /= y ]

-- The parameter names, in the fixed order they are assigned: the scale, the translate, the bounding
-- box, the two cutting planes and the cutting extent.
paramNames :: [T.Text]
paramNames =
  [ "scale_factor", "translate_offset", "bbox_size", "cut_z_min", "cut_z_max", "cut_extent" ]

-- The name at the start of a line, for the assignment checks: the leading spaces dropped, up to the
-- first space, so `scale_factor = 1;` gives `scale_factor` and a body line gives its keyword.
lineName :: T.Text -> T.Text
lineName = T.takeWhile (/= ' ') . T.dropWhile (== ' ')

-- The parameter names of the file, the six lines after the header, in order.
assignedNames :: T.Text -> [T.Text]
assignedNames = map lineName . take 6 . drop 1 . T.lines

-- The body of the file, the lines after the six parameter assignments.
bodyText :: T.Text -> T.Text
bodyText = T.unlines . drop 7 . T.lines

spec :: Spec
spec = do
  describe "scadString" $ do
    it "quotes a plain path" $ do
      scadString "mesh/clean.stl" `shouldBe` Right "\"mesh/clean.stl\""
    it "escapes a path with spaces" $ do
      scadString "my scans/model 1.stl" `shouldBe` Right "\"my scans/model 1.stl\""
    it "escapes a backslash (Windows-style path)" $ do
      scadString "C:\\mesh\\clean.stl" `shouldBe` Right "\"C:\\\\mesh\\\\clean.stl\""
    it "escapes a quote" $ do
      scadString "path\"name" `shouldBe` Right "\"path\\\"name\""
    it "escapes a tab" $ do
      scadString "mesh\tclean.stl" `shouldBe` Right "\"mesh\\tclean.stl\""
    it "escapes a carriage return" $ do
      scadString "mesh\rclean.stl" `shouldBe` Right "\"mesh\\rclean.stl\""
    it "escapes a newline" $ do
      scadString "mesh\nclean.stl" `shouldBe` Right "\"mesh\\nclean.stl\""
    it "writes a non-ASCII character as is" $ do
      scadString "fichiers/mésh.stl" `shouldBe` Right "\"fichiers/mésh.stl\""
    it "refuses an empty path" $ do
      scadString "" `shouldSatisfy` isLeft
    it "refuses a control character" $ do
      scadString "\x01" `shouldSatisfy` isLeft
    it "refuses a DEL control character" $ do
      scadString "\DEL" `shouldSatisfy` isLeft

  describe "scadNumber" $ do
    it "formats a positive integer" $ do
      scadNumber 1 `shouldBe` Right "1"
    it "formats zero" $ do
      scadNumber 0.0 `shouldBe` Right "0"
    it "formats negative zero as 0" $ do
      scadNumber (-0.0) `shouldBe` Right "0"
    it "formats a rational number" $ do
      scadNumber (-12.5) `shouldBe` Right "-12.5"
    it "formats a small factor" $ do
      scadNumber 0.0005 `shouldBe` Right "0.0005"
    it "formats a large integer" $ do
      scadNumber 1000 `shouldBe` Right "1000"
    it "writes a small exponent without exponent notation" $ do
      scadNumber (1e-9 :: Double) `shouldBe` Right "0.000000001"
    it "writes a large exponent without exponent notation" $ do
      scadNumber (1e12 :: Double) `shouldBe` Right "1000000000000"
    it "refuses NaN" $ do
      scadNumber (0.0/0.0 :: Double) `shouldSatisfy` isLeft
    it "refuses the infinities" $ do
      scadNumber (1.0/0.0 :: Double) `shouldSatisfy` isLeft
      scadNumber (-1.0/0.0 :: Double) `shouldSatisfy` isLeft

  describe "meshRef" $ do
    it "gives the relative path when the mesh is in the .scad directory" $ do
      let mesh = CleanedMesh { cleanedMesh = "/tmp/scan3d-test/cleaned.ply", cleanedScale = 1.0, cleanedUnit = Metres }
      meshRef "/tmp/scan3d-test/model.scad" mesh `shouldBe` "cleaned.ply"
    it "gives the relative path when the mesh is in a subdirectory of the .scad directory" $ do
      let mesh = CleanedMesh { cleanedMesh = "/tmp/scan3d-test/mesh/cleaned.ply", cleanedScale = 1.0, cleanedUnit = Metres }
      meshRef "/tmp/scan3d-test/model.scad" mesh `shouldBe` "mesh/cleaned.ply"
    it "keeps the absolute path when the mesh is outside the .scad directory" $ do
      let mesh = CleanedMesh { cleanedMesh = "/elsewhere/cleaned.ply", cleanedScale = 1.0, cleanedUnit = Metres }
      meshRef "/tmp/scan3d-test/model.scad" mesh `shouldBe` "/elsewhere/cleaned.ply"
    it "keeps the absolute path when the .scad directory name is a prefix of another" $ do
      let mesh = CleanedMesh { cleanedMesh = "/w/out2/m.ply", cleanedScale = 1.0, cleanedUnit = Metres }
      meshRef "/w/out/model.scad" mesh `shouldBe` "/w/out2/m.ply"

  describe "renderScad" $ do
    let mm = CleanedMesh { cleanedMesh = "path/mesh.stl", cleanedScale = 1.0, cleanedUnit = Metres }
        mMetre = CleanedMesh { cleanedMesh = "path/mesh.stl", cleanedScale = 0.0005, cleanedUnit = Metres }
    it "names the unit in the header" $ do
      let expected = T.unlines
            [ "// unit: metres"
            , "scale_factor = 1;"
            , "translate_offset = [0, 0, 0];"
            , "bbox_size = undef;"
            , "cut_z_min = undef;"
            , "cut_z_max = undef;"
            , "cut_extent = 1000;"
            , bodyOf "path/mesh.stl"
            ]
      renderScad "path/mesh.stl" mm `shouldBe` expected
    it "names metres in the header" $ do
      let expected = T.unlines
            [ "// unit: metres"
            , "scale_factor = 0.0005;"
            , "translate_offset = [0, 0, 0];"
            , "bbox_size = undef;"
            , "cut_z_min = undef;"
            , "cut_z_max = undef;"
            , "cut_extent = 1000;"
            , bodyOf "path/mesh.stl"
            ]
      renderScad "path/mesh.stl" mMetre `shouldBe` expected
    it "renders the same record into the same text" $ do
      renderScad "path/mesh.stl" mm `shouldBe` renderScad "path/mesh.stl" mm
    it "differs only on the import line when the mesh path differs" $ do
      let a = renderScad "path/a.stl" mm { cleanedMesh = "path/a.stl" }
          b = renderScad "path/b.stl" mm { cleanedMesh = "path/b.stl" }
      diffLines a b `shouldBe` [11]
    it "differs only on the scale_factor line when the scale factor differs" $ do
      let a = renderScad "path/mesh.stl" mm
          b = renderScad "path/mesh.stl" mm { cleanedScale = 1.5 }
      diffLines a b `shouldBe` [1]

  describe "parametric parameters" $ do
    let mm = CleanedMesh { cleanedMesh = "path/mesh.stl", cleanedScale = 1.0, cleanedUnit = Metres }
    it "assigns each parameter once, in the fixed order" $ do
      let file = renderScad "path/mesh.stl" mm
      assignedNames file `shouldBe` paramNames
      all (\n -> length (filter (\line -> lineName line == n) (T.lines file)) == 1) paramNames `shouldBe` True
    it "uses each parameter in the body" $ do
      let file = renderScad "path/mesh.stl" mm
      all (`T.isInfixOf` bodyText file) paramNames `shouldBe` True
    it "carries the mesh scale in the body" $ do
      let file = renderScad "path/mesh.stl" mm
      T.isInfixOf "scale(scale_factor)" (bodyText file) `shouldBe` True

  describe "the cutting planes" $ do
    let mm = CleanedMesh { cleanedMesh = "mesh/clean.stl", cleanedScale = 1.0, cleanedUnit = Metres }
    it "subtracts the slab below cut_z_min and adds the one above cut_z_max" $ do
      let ls = T.lines (renderScad "mesh/clean.stl" mm)
          slab name = case filter (T.isInfixOf ("is_undef(" <> name <> "))")) ls of
            [l] -> l
            _ -> T.empty
      slab "cut_z_min" `shouldSatisfy` T.isInfixOf "cut_z_min - cut_extent / 2"
      slab "cut_z_max" `shouldSatisfy` T.isInfixOf "cut_z_max + cut_extent / 2"

  describe "exportOpenSCAD" $ do
    it "writes a parametric file for a cleaned mesh" $ do
      withSystemTempDirectory "scad-test" $ \dir -> do
        let scadPath = dir </> "model.scad"
            mesh = CleanedMesh { cleanedMesh = "mesh/clean.stl", cleanedScale = 1.0, cleanedUnit = Metres }
        exportOpenSCAD mesh scadPath
        contents <- TIO.readFile scadPath
        let expected = T.unlines
              [ "// unit: metres"
              , "scale_factor = 1;"
              , "translate_offset = [0, 0, 0];"
              , "bbox_size = undef;"
              , "cut_z_min = undef;"
              , "cut_z_max = undef;"
              , "cut_extent = 1000;"
              , bodyOf "mesh/clean.stl"
              ]
        contents `shouldBe` expected
    it "is deterministic" $ do
      withSystemTempDirectory "scad-test-deterministic" $ \dir -> do
        let mesh = CleanedMesh { cleanedMesh = "mesh/clean.stl", cleanedScale = 1.5, cleanedUnit = Metres }
        exportOpenSCAD mesh (dir </> "first.scad")
        exportOpenSCAD mesh (dir </> "second.scad")
        first <- TIO.readFile (dir </> "first.scad")
        second <- TIO.readFile (dir </> "second.scad")
        first `shouldBe` second

  describe "runOpenScad" $ do
    it "writes the .scad file and reports its path" $ do
      withSystemTempDirectory "scad-test-open" $ \dir -> do
        TIO.writeFile (dir </> "cleaned-mesh.txt") $ T.unlines
          [ "mesh mesh/clean.stl"
          , "scale 1.0"
          , "unit m"
          ]
        res <- runOpenScad dir
        case res of
          Left e -> expectationFailure ("unexpected error: " <> T.unpack e)
          Right path -> do
            path `shouldBe` (dir </> "model.scad")
            doesFileExist path `shouldReturn` True
    it "fails with an error naming the file when the record is missing" $ do
      withSystemTempDirectory "scad-test-open-missing" $ \dir -> do
        res <- runOpenScad dir
        case res of
          Left e -> e `shouldSatisfy` T.isInfixOf "cleaned-mesh.txt"
          Right _ -> expectationFailure "expected failure"
