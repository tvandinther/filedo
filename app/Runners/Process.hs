module Runners.Process
  ( runProcess,
  )
where

import Actions.Compile (CompileJob (..), CompileSuccess (..), compile)
import Actions.Process (ProcessError (..), ProcessJob (..), ProcessSuccess (..), process)
import Commands.Process (ProcessOptions (..))
import Control.Concurrent.Async (mapConcurrently)
import Control.Monad (unless)
import Control.Monad.Extra (concatMapM)
import Data.Either (lefts)
import Data.Set qualified as Set
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml (prettyPrintParseException)
import Data.Yaml qualified as YAML
import Options (GlobalOptions (quiet))
import Runners.Compile (getData, printWarnings)
import System.Directory.Extra (listDirectories, listFiles)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (addTrailingPathSeparator, takeBaseName, takeDirectory, takeFileName, (</>))
import System.IO (hClose, hPutStr)
import System.Process (StdStream (..), createProcess, shell, std_in, waitForProcess)
import Types (Directory (..))
import Types.Command (Cmd (..), Command (..), ExecCmd (..), ExecOpts (..), prettyPrintExecCmd, printCmd, printExecCmd)
import Types.FileScoped (FileScoped (..))
import Types.LazyFile (readLazy)
import Types.Rule (Rule)

runProcess :: GlobalOptions -> ProcessOptions -> IO ()
runProcess globalOpts (ProcessOptions d rf _ [] _ dry) = do
  rootRule <- YAML.decodeFileEither rf
  case rootRule of
    Left err -> putStrLn $ prettyPrintParseException err
    Right r -> processRule r d dry (quiet globalOpts)
runProcess globalOpts (ProcessOptions d rf _ dfs w dry) = processWithData d rf dfs w dry (quiet globalOpts)

processWithData :: Directory -> FilePath -> [FilePath] -> Bool -> DryRun -> Quiet -> IO ()
processWithData d rf dfs w dry q = do
  mergedData <- getData dfs
  case mergedData of
    Left err -> print err
    Right jv -> do
      lazyRf <- readLazy ("/" </> rf) rf
      let job = CompileJob jv $ Set.singleton lazyRf
      case compile job of
        Left err -> print err
        Right s -> do
          eRule <- compiledRule lazyRf s
          case eRule of
            Left err -> print err
            Right r -> processRule r d dry q
  where
    compiledRule lf (CompileSuccess get) = do
      let (warnings, template) = get lf
      unless q $ printWarnings w warnings
      pure . YAML.decodeEither' . encodeUtf8 . value $ template

type DryRun = Bool

type Quiet = Bool

processRule :: Rule -> Directory -> DryRun -> Quiet -> IO ()
processRule r d True _ = do
  allTargets <- listAllRecursive $ unDirectory d
  let res = process $ ProcessJob "" r allTargets
  case res of
    Left err -> putStrLn $ getMessage err
    Right cs -> putStrLn $ unlines $ numberedLines $ prettyPrintExecCmd <$> cmds cs
  where
    numberedLines = Prelude.zipWith (\n s -> show n ++ "| " ++ s) [(1 :: Int) ..]
processRule r d False q = do
  allTargets <- listAllRecursive $ unDirectory d
  let res = process $ ProcessJob "" r allTargets
  case res of
    Left err -> putStrLn $ getMessage err
    Right cs -> do
      success <- runCmds q (cmds cs)
      unless success $ exitWith (ExitFailure 1)

-- | Run a list of commands respecting parallelise, ignoreErrors, and useStdIn flags.
-- Consecutive commands with parallelise=True are batched and run concurrently.
-- Returns False if any unignored command fails.
runCmds :: Quiet -> [ExecCmd] -> IO Bool
runCmds _ [] = return True
runCmds q (cmd : rest)
  | eoParallelise (ecOpts cmd) = do
      let (parallelGroup, remaining) = span (eoParallelise . ecOpts) (cmd : rest)
      results <- mapConcurrently (runExecCmd q) parallelGroup
      let failures = lefts results
      if null failures
        then runCmds q remaining
        else mapM_ putStrLn failures >> return False
  | otherwise = do
      result <- runExecCmd q cmd
      case result of
        Right () -> runCmds q rest
        Left err -> putStrLn err >> return False

runExecCmd :: Quiet -> ExecCmd -> IO (Either String ())
runExecCmd q ec@(ExecCmd cmd opts) = do
  unless q $ putStrLn $ "Running: " ++ printExecCmd ec
  exitCode <- runCommand (eoUseStdIn opts) cmd
  case exitCode of
    ExitSuccess -> return $ Right ()
    ExitFailure n ->
      if eoIgnoreErrors opts
        then return $ Right ()
        else return $ Left $ "Command failed with exit code " ++ show n ++ ": " ++ printCmd cmd

-- | Execute a single command, optionally piping the target file's content to stdin.
-- Hooks (Unscoped) always run normally regardless of the useStdIn flag.
runCommand :: Bool -> Cmd -> IO ExitCode
runCommand _ (Unscoped (Command c)) =
  systemSh $ unwords c
runCommand False (Scoped (FileScoped p (Command c))) =
  systemSh $ buildEnvSetup p ++ unwords c
runCommand True (Scoped (FileScoped p (Command c))) = do
  let shellCmd = buildEnvSetup p ++ unwords c
  fileContents <- readFile p
  (Just hin, _, _, ph) <- createProcess (shell shellCmd) {std_in = CreatePipe}
  hPutStr hin fileContents
  hClose hin
  waitForProcess ph

-- | Run a shell command string and return its exit code.
systemSh :: String -> IO ExitCode
systemSh cmd = do
  (_, _, _, ph) <- createProcess (shell cmd)
  waitForProcess ph

-- | Build the shell export preamble injecting file path metadata variables.
buildEnvSetup :: FilePath -> String
buildEnvSetup p =
  "export filepath=" ++ shellQuote p
    ++ "; export filename=" ++ shellQuote (takeFileName p)
    ++ "; export basename=" ++ shellQuote (takeBaseName p)
    ++ "; export dirname=" ++ shellQuote (takeDirectory p)
    ++ "; "

-- | Single-quote a string for safe use in a POSIX shell command.
-- Single quotes pass everything through literally; single quotes within the
-- value are escaped by ending the quoted string, inserting \', then re-opening.
shellQuote :: String -> String
shellQuote s = "'" ++ concatMap escape s ++ "'"
  where
    escape '\'' = "'\\''"
    escape c = [c]

listAllRecursive :: FilePath -> IO [FilePath]
listAllRecursive path = do
  fs <- listFiles path
  ds <- listDirectories path
  rest <- concatMapM listAllRecursive ds
  return $ fs ++ (addTrailingPathSeparator <$> ds) ++ rest
