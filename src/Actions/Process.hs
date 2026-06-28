module Actions.Process
  ( ProcessJob (..),
    ProcessSuccess (..),
    ProcessError (..),
    process,
    expandCommand,
  )
where

import Data.List.Extra (sortOn)
import Data.Ord (Down (..))
import System.FilePath ((</>))
import System.FilePath.Glob (compile, decompile, match, simplify)
import Types.Command (Cmd (..), ExecCmd (..), ExecOpts (..), defaultExecOpts)
import Types.FileScoped (FileScoped (..))
import Types.Rule (Command (..), GlobPattern, Rule (..))

data ProcessJob = ProcessJob
  { targetDirectory :: String,
    rule :: Rule,
    files :: [FilePath]
  }

newtype ProcessSuccess = ProcessSuccess
  {cmds :: [ExecCmd]}
  deriving (Show)

newtype ProcessError = ProcessError {getMessage :: String} deriving (Show)

process :: ProcessJob -> Either ProcessError ProcessSuccess
process job = Right $ ProcessSuccess $ processRule (files job) (rule job)

processRule :: [FilePath] -> Rule -> [ExecCmd]
processRule fps r = processRule' fps (targets r) r

processRule' :: [FilePath] -> [GlobPattern] -> Rule -> [ExecCmd]
processRule' _ _ (Rule {skip = True}) = []
processRule' fs rootPatterns r =
  allCommands
    ++ concatMap
      (processRule' fs newRoots)
      (prioritisedSubrules r)
  where
    prioritisedSubrules r' = sortOn (Down . priority) $ rules r'
    newRoots = cartesianConcatGlobs rootPatterns (targets r)
    opts =
      ExecOpts
        { eoIgnoreErrors = ignoreErrors r
        , eoUseStdIn = useStdIn r
        , eoParallelise = parallelise r
        }
    -- hooks always run sequentially; they respect ignoreErrors from their rule
    hookOpts = defaultExecOpts {eoIgnoreErrors = ignoreErrors r}
    expandedCommands = expandCommand rootPatterns fs r
    fileCmds = map (\fc -> ExecCmd (Scoped fc) opts) expandedCommands
    allCommands = addPreHook r hookOpts $ addPostHook r hookOpts fileCmds

addPreHook :: Rule -> ExecOpts -> [ExecCmd] -> [ExecCmd]
addPreHook (Rule {pre = Command []}) _ cs = cs
addPreHook (Rule {pre = hook}) opts cs = ExecCmd (Unscoped hook) opts : cs

addPostHook :: Rule -> ExecOpts -> [ExecCmd] -> [ExecCmd]
addPostHook (Rule {post = Command []}) _ cs = cs
addPostHook (Rule {post = hook}) opts cs = cs ++ [ExecCmd (Unscoped hook) opts]

expandCommand :: [GlobPattern] -> [FilePath] -> Rule -> [FileScoped Command]
expandCommand _ _ (Rule {command = Command []}) = []
expandCommand rootPatterns fs (Rule {command = cmd, targets = tInclude, exclude = tExclude}) =
  flip FileScoped cmd <$> filteredFiles
  where
    filteredFiles = filter (\fp -> isIncludedFile fp && not (isExcludedFile fp)) fs
    isIncludedFile fp = any (`match` fp) (cartesianConcatGlobs rootPatterns tInclude)
    isExcludedFile fp = any (`match` fp) (cartesianConcatGlobs rootPatterns tExclude)

cartesianConcatGlobs :: [GlobPattern] -> [GlobPattern] -> [GlobPattern]
cartesianConcatGlobs [] _ = []
cartesianConcatGlobs _ [] = []
cartesianConcatGlobs roots subs =
  simplify . compile
    <$> [root </> sub | root <- decompile <$> roots, sub <- decompile <$> subs]
