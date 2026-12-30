-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | The command line of @scan3d@: the sub-commands and the parsing of their arguments.
module Scan3D.CLI
  ( Command (..)
  , CliError (..)
  , validCommands
  , parseCommand
  , renderCliError
  , Stage (..)
  , scanPlan
  , runScan
  ) where

import Data.Text (Text)
import Data.Text qualified as T

-- | A parsed sub-command of @scan3d@.
data Command
  = CmdProbe FilePath
  | CmdFrames FilePath FilePath
  | CmdReconstruct FilePath
  | CmdClean FilePath
  | CmdOpenScad FilePath
  | CmdScan FilePath FilePath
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

-- | The names of the sub-commands, in the order of the chain.
validCommands :: [Text]
validCommands = ["probe", "frames", "reconstruct", "clean", "openscad", "scan"]

-- | Parse the arguments of @scan3d@ (the sub-command first). It is case-sensitive.
parseCommand :: [Text] -> Either CliError Command
parseCommand [] = Left (MissingCommand validCommands)
parseCommand (name : args) = case (name, map T.unpack args) of
  ("probe", [v]) -> Right (CmdProbe v)
  ("frames", [v, d]) -> Right (CmdFrames v d)
  ("reconstruct", [d]) -> Right (CmdReconstruct d)
  ("clean", [d]) -> Right (CmdClean d)
  ("openscad", [d]) -> Right (CmdOpenScad d)
  ("scan", [v, d]) -> Right (CmdScan v d)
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
usage n = n <> " " <> case n of
  "probe" -> "VIDEO"
  "frames" -> "VIDEO WORKDIR"
  "scan" -> "VIDEO WORKDIR"
  _ -> "WORKDIR"

-- | A stage of the chain run by @scan@.
data Stage = StageProbe | StageFrames | StageReconstruct | StageClean | StageOpenScad
  deriving stock (Eq, Show, Enum, Bounded)

-- | The stages @scan@ runs, each once, in order.
scanPlan :: [Stage]
scanPlan = [StageProbe, StageFrames, StageReconstruct, StageClean, StageOpenScad]

-- | Run the stages of 'scanPlan' in order with the given runner. It stops at the first
-- failing stage, returns it with its error, and never runs a later stage.
runScan :: Monad m => (Stage -> m (Either Text ())) -> m (Either (Stage, Text) ())
runScan run = go scanPlan
  where
    go [] = pure (Right ())
    go (st : rest) =
      run st >>= \case
        Left e -> pure (Left (st, e))
        Right () -> go rest
