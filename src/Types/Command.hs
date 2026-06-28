module Types.Command
  ( Cmd (..),
    Command (..),
    ExecOpts (..),
    ExecCmd (..),
    defaultExecOpts,
    printCmd,
    prettyPrintCmd,
    prettyPrintCommand,
    printExecCmd,
    prettyPrintExecCmd,
  )
where

import Data.Text qualified as T
import Data.Vector (toList)
import Data.Yaml (FromJSON)
import Data.Yaml qualified as YAML
import Types.FileScoped (FileScoped (..))

data Cmd = Unscoped Command | Scoped (FileScoped Command) deriving (Show)

newtype Command = Command {unCommand :: [String]}
  deriving (Show)

instance FromJSON Command where
  parseJSON (YAML.String s) = return $ Command [T.unpack s]
  parseJSON (YAML.Array xs) = Command <$> Prelude.mapM YAML.parseJSON (toList xs)
  parseJSON _ = fail "Command must be a string or an array of strings"

data ExecOpts = ExecOpts
  { eoIgnoreErrors :: Bool
  , eoUseStdIn :: Bool
  , eoParallelise :: Bool
  }
  deriving (Show)

defaultExecOpts :: ExecOpts
defaultExecOpts =
  ExecOpts
    { eoIgnoreErrors = False
    , eoUseStdIn = False
    , eoParallelise = False
    }

data ExecCmd = ExecCmd
  { ecCmd :: Cmd
  , ecOpts :: ExecOpts
  }
  deriving (Show)

printCmd :: Cmd -> String
printCmd (Unscoped c) = unwords $ unCommand c
printCmd (Scoped (FileScoped _ c)) = unwords (unCommand c)

prettyPrintCmd :: Cmd -> String
prettyPrintCmd (Unscoped c) = prettyPrintCommand c
prettyPrintCmd (Scoped (FileScoped s c)) = s ++ ": " ++ prettyPrintCommand c

prettyPrintCommand :: Command -> String
prettyPrintCommand (Command cs) = unwords cs

printExecCmd :: ExecCmd -> String
printExecCmd = printCmd . ecCmd

prettyPrintExecCmd :: ExecCmd -> String
prettyPrintExecCmd = prettyPrintCmd . ecCmd
