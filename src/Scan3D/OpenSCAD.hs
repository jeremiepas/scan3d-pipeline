-- | Parametric OpenSCAD.
--
-- 'exportOpenSCAD' turns a 'Scan3D.Mesh.CleanedMesh' into a @.scad@ file: a header that names the
-- unit of the mesh, a block of named parameters the user edits, and a body that imports the mesh and
-- applies the parameters. The rendering is deterministic (see 'renderScad'): the same mesh always
-- produces the same text.
--
-- The file is OpenSCAD 2021.01 (the design cites its lexer and builtins): the strings are quoted
-- with the five escapes of its lexer, the numbers are decimal without exponent, and the @scale@,
-- @translate@, @difference@, @intersection@, @cube@, @import@ and @is_undef@ used below are its
-- builtins.
module Scan3D.OpenSCAD
  ( scadString
  , scadNumber
  , meshRef
  , renderScad
  , exportOpenSCAD
  ) where

import Data.Either (fromRight)
import Data.Char (ord)
import Data.List (isSuffixOf)
import Numeric (showFFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.Mesh (CleanedMesh (..))
import Scan3D.Mesh.Scale (Unit (..))
import System.FilePath (isRelative, makeRelative, normalise, splitDirectories, takeDirectory)

-- | A 'CleanedMesh' as OpenSCAD: the header, the parameters, then the body. 'renderScad' takes the
-- mesh reference in the @.scad@ file (see 'meshRef') and the record, and quotes the reference with
-- 'scadString'; 'exportOpenSCAD' composes 'meshRef' and 'renderScad'. The output is a fixed text:
-- the same record gives the same file.
--
-- The function is pure and total, so a reference 'scadString' refuses (an empty path, or one with a
-- control character) cannot fail here: it renders as an empty @import("")@, which OpenSCAD itself
-- rejects. 'exportOpenSCAD' is the entry point that refuses such a path and writes no file, so this
-- degradation is only reachable by calling 'renderScad' directly.
renderScad :: FilePath -> CleanedMesh -> Text
renderScad ref cm =
  T.unlines
    [ "// unit: " <> unitName (cleanedUnit cm)
    , "scale_factor = " <> scaleOf cm <> ";"
    , "translate_offset = [0, 0, 0];"
    , "bbox_size = undef;"
    , "cut_z_min = undef;"
    , "cut_z_max = undef;"
    , "cut_extent = 1000;"
    , body
    ]
  where
    -- A scale that 'scadNumber' refuses (NaN or infinite) has no OpenSCAD literal, and the pipeline
    -- never produces one: 'scaleFrom' refuses a non-positive or non-finite factor. A record edited
    -- by hand can still carry one; it renders as @0@ rather than failing the whole file.
    scaleOf = fromRight "0" . scadNumber . cleanedScale

    -- The body imports the mesh and applies every parameter the user edits, each by its name assigned
    -- once in the block above with its fixed default. It scales and translates the imported mesh, then
    -- clips it to a centred cube of the bounding box, and subtracts a centred cube of the cutting extent
    -- below `cut_z_min` and one above `cut_z_max`; each clip is guarded by `if (!is_undef(…))`, so with
    -- the default `undef` parameters the body renders the scaled mesh unchanged. The factor value
    -- appears only on the scale_factor line, so a diff shows only what changed.
    body =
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

-- | The label of a unit in the header, the full word the header names: @metres@, @millimetres@.
unitName :: Unit -> Text
unitName Metres = "metres"

-- | The path of the mesh, relative to the @.scad@ file when it is inside its directory, absolute
-- otherwise. The two agree when OpenSCAD resolves the reference (relative to the @.scad@ file,
-- absolute as is): resolving 'meshRef' gives back the record's path.
meshRef :: FilePath -> CleanedMesh -> FilePath
meshRef scadPath m
  | relative = rel
  | otherwise = cleanedMesh m
  where
    dir = normalise (takeDirectory scadPath)
    mp = normalise (cleanedMesh m)
    rel = makeRelative dir mp
    relative = isRelative rel && ".." `notElem` splitDirectories rel

-- | A 'CleanedMesh' as a @.scad@ file, written at the given path. The mesh reference is resolved
-- from the path (see 'meshRef') and quoted (see 'scadString'): a path the lexer cannot quote is an
-- error naming the reason, and no file is written.
exportOpenSCAD :: CleanedMesh -> FilePath -> IO ()
exportOpenSCAD m scadPath = do
  let ref = meshRef scadPath m
  case scadString ref of
    Left e -> ioError (userError ("cannot export OpenSCAD: " <> T.unpack e))
    Right _ -> writeFile scadPath (T.unpack (renderScad ref m))

-- | A file path as an OpenSCAD string literal: it starts and ends with @\"@ and contains no
-- unescaped @\"@, so it cannot end early or inject code. The five escapes of the 2021.01 lexer are
-- applied (@\\\\@, @\\\"@, @\\n@, @\\t@, @\\r@); a raw newline would be dropped by the lexer, so it
-- is escaped too. The C0 range and U+007F are refused as well: they need no escaping in practice, and
-- refusing the whole control range keeps the quoted form unambiguous.
-- The empty path is refused.
scadString :: FilePath -> Either Text Text
scadString p
  | null p = Left "the mesh path is empty"
  | otherwise = (\parts -> "\"" <> T.concat parts <> "\"") <$> traverse esc p
  where
    esc '\\' = Right "\\\\"
    esc '"' = Right "\\\""
    esc '\n' = Right "\\n"
    esc '\t' = Right "\\t"
    esc '\r' = Right "\\r"
    esc ch
      | ch < ' ' = Left ("the mesh path contains the control character U+" <> T.pack (toHex4 (ord ch)))
      | ch == '\DEL' = Left ("the mesh path contains the control character U+" <> T.pack (toHex4 (ord ch)))
      | otherwise = Right (T.pack [ch])

-- | A finite number as an OpenSCAD number: the shortest decimal that reads back to the same value,
-- without exponent, so it matches the 2021.01 number token. A trailing @.0@ is dropped, @-0@ becomes
-- @0@, and @NaN@ and the infinities are refused (no number token denotes them).
scadNumber :: Double -> Either Text Text
scadNumber d
  | isNaN d = Left "the scale factor is not a number"
  | isInfinite d = Left "the scale factor is infinite"
  | otherwise = Right (T.pack fixZero)
  where
    s = showFFloat Nothing d ""
    dot = if ".0" `isSuffixOf` s then init (init s) else s
    fixZero = if dot == "-0" then "0" else dot

-- | Four hex digits of a code point, for the messages of 'scadString'.
toHex4 :: Int -> String
toHex4 n = let h = toHex n in replicate (4 - length h) '0' <> h

-- | The hexadecimal of a non-negative integer.
toHex :: Int -> String
toHex 0 = "0"
toHex n = toHex (n `div` 16) <> [hexDigits !! (n `mod` 16)]

-- | The hexadecimal digits, used by 'toHex'.
hexDigits :: String
hexDigits = "0123456789abcdef"
