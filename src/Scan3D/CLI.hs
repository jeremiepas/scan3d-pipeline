-- | The command line of @scan3d@: the sub-command parsing and the OpenSCAD stage.
--
-- 'parseCommand' reads the single argument after the sub-command name, 'runOpenScad' executes the
-- stage: it reads the record the clean stage wrote in the working directory and writes the
-- @.scad@ file next to it. The other stages of the pipeline are delivered by later changes and
-- parse here without a runner.

module Scan3D.CLI
  ( Command (..)
  , CliError (..)
  , validCommands
  , parseCommand
  , renderCliError
  , runOpenScad
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Scan3D.Mesh (CleanedMesh (..))
import Scan3D.Mesh.Scale (Unit (..))
import System.Directory (doesFileExist)
import Scan3D.OpenSCAD (exportOpenSCAD)
import System.FilePath ((</>))
import Text.Read (readMaybe)

-- | A parsed sub-command of @scan3d@. Each carries its directory (and the video for the stages
-- upstream of the clean stage). @CmdClean@ and @CmdOpenScad@ are the stages of the chain; the
-- others are parsed but have no runner yet.
data Command
  = CmdClean FilePath
  | CmdOpenScad FilePath
  deriving stock (Eq, Show)

-- | Why the arguments of @scan3d@ were refused.
data CliError
  = -- | No sub-command was given; carries the valid names.
    MissingCommand [Text]
  | -- | The first word is not a sub-command; carries that word and the valid names.
    UnknownCommand Text [Text]
  | -- | A known sub-command got missing or extra arguments; carries its name.
    BadArguments Text
  deriving stock (Eq, Show)

-- | The names of the sub-commands, in the order of the chain. @clean@ precedes @openscad@; the
-- stages between them are parsed here but delivered by later changes.
validCommands :: [Text]
validCommands = ["clean", "openscad"]

-- | Parse the arguments of @scan3d@ (the sub-command first). It is case-sensitive.
parseCommand :: [Text] -> Either CliError Command
parseCommand [] = Left (MissingCommand validCommands)
parseCommand (name : args) = case (name, map T.unpack args) of
  ("clean", [d]) -> Right (CmdClean d)
  ("openscad", [d]) -> Right (CmdOpenScad d)
  _
    | name `elem` validCommands -> Left (BadArguments name)
    | otherwise -> Left (UnknownCommand name validCommands)

-- | The text shown to the user for a 'CliError'.
renderCliError :: CliError -> Text
renderCliError = \case
  MissingCommand valid -> "missing sub-command; valid: " <> T.intercalate ", " valid
  UnknownCommand w valid -> "unknown sub-command " <> w <> "; valid: " <> T.intercalate ", " valid
  BadArguments n -> "wrong arguments for the sub-command " <> n <> "; usage: scan3d " <> usage n

-- | The expected arguments of a sub-command.
usage :: Text -> Text
usage n = n <> " WORKDIR"

-- | The name of the cleaned-mesh record the clean stage wrote in the working directory.
cleanedFile :: FilePath
cleanedFile = "cleaned-mesh.txt"

-- | The name of the @.scad@ file the stage writes in the working directory.
scadFile :: FilePath
scadFile = "model.scad"

-- | A cleaned mesh record parsed from its text: the mesh path, then the scale factor, then the
-- unit (@metres@ or @millimetres@), one per line.
parseCleaned :: Text -> Either Text CleanedMesh
parseCleaned t =
  case filter (not . T.null) (map T.strip (T.lines t)) of
    [meshLine, scaleLine, unitLine] ->
      case readMaybe (T.unpack scaleLine) of
        Nothing -> Left ("invalid scale factor: " <> scaleLine)
        Just s -> case unitLine of
          "metres" -> Right (CleanedMesh (T.unpack meshLine) s Metres)
          "millimetres" -> Right (CleanedMesh (T.unpack meshLine) s Millimetres)
          u -> Left ("invalid unit: " <> u)
    _ -> Left "expected three lines: the mesh path, the scale factor, the unit"

-- | A cleaned mesh record read from the file. The missing file and a malformed record are
-- errors naming the file.
readCleaned :: FilePath -> IO (Either Text CleanedMesh)
readCleaned fp = do
  exists <- doesFileExist fp
  if not exists
    then pure (Left ("cannot read the cleaned mesh record " <> T.pack fp))
    else parseCleaned <$> TIO.readFile fp

-- | The @openscad@ sub-command: read the cleaned mesh record '<dir>/cleaned-mesh.txt' from the
-- working directory, render the @.scad@ file of the record with 'Scan3D.OpenSCAD.exportOpenSCAD'
-- and write it at '<dir>/model.scad'. The missing record and an unreadable record are errors
-- naming the file; the mesh the record cannot quote is the error of 'exportOpenSCAD' itself.
runOpenScad :: FilePath -> IO (Either Text FilePath)
runOpenScad dir =
  readCleaned (dir </> cleanedFile) >>= \case
    Left e -> pure (Left e)
    Right m -> do
      let scadPath = dir </> scadFile
      exportOpenSCAD m scadPath
      pure (Right scadPath)
