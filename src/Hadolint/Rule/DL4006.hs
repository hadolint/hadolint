module Hadolint.Rule.DL4006 (rule) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Hadolint.Pragma (parseShell)
import Hadolint.Rule
import Hadolint.Shell (ParsedShell)
import qualified Hadolint.Shell as Shell
import Language.Docker.Syntax

-- | What is known about the shell that runs the `RUN` instructions.
data ShellInfo = ShellInfo
  { nonPosix :: Bool,
    pipefail :: Bool
  }

-- | The shell of the current stage, the shell of stages that do not inherit
-- one, and the shell of every named stage so that stages built on top of them
-- inherit it.
data Acc = Acc
  { inStage :: Bool,
    current :: Maybe Text,
    shell :: ShellInfo,
    defaultShell :: ShellInfo,
    stages :: Map Text ShellInfo
  }

rule :: Rule ParsedShell
rule = customRule check (emptyState (Acc False Nothing posixShell posixShell Map.empty))
  where
    code = "DL4006"
    severity = DLWarningC
    message =
      "Set the SHELL option -o pipefail before RUN with a pipe in it. If you are using \
      \/bin/sh in an alpine image or if your shell is symlinked to busybox then consider \
      \explicitly setting your SHELL to /bin/ash, or disable this check"

    check _ st (From BaseImage {image, alias}) = st |> modify (enterStage image alias)
    check _ st (Comment com) =
      case parseShell com of
        Just sh -> st |> modify (shellPragma (isNonPosixShell sh))
        Nothing -> st
    check _ st (Shell args) =
      st
        |> modify
          ( setShell
              ShellInfo
                { nonPosix = foldArguments (isNonPosixShell . Shell.original) args,
                  pipefail = foldArguments hasPipefailOption args
                }
          )
    check line st (Run (RunArgs (ArgumentsList args) _))
      | Shell.execFormNeedsPipefail args = st |> addFail CheckFailure {..}
      | otherwise = st
    check line st (Run (RunArgs args _))
      | pipesAreSafe (shell (state st)) = st
      | foldArguments Shell.hasPipes args
      , not (foldArguments Shell.heredocSetsPipefail args) =
          st |> addFail CheckFailure {..}
      | otherwise = st
    check _ st _ = st

    pipesAreSafe ShellInfo {nonPosix, pipefail} = nonPosix || pipefail
    isNonPosixShell name = any (`Text.isPrefixOf` name) Shell.nonPosixShells
    hasPipefailOption script =
      not $
        null
          [ True
            | cmd@(Shell.Command name arguments _) <- Shell.presentCommands script,
              Shell.shellBasename name `elem` ["bash", "zsh", "ash"],
              Shell.hasFlag "o" cmd,
              arg <- Shell.arg <$> arguments,
              arg == "pipefail"
          ]
{-# INLINEABLE rule #-}

posixShell :: ShellInfo
posixShell = ShellInfo {nonPosix = False, pipefail = False}

enterStage :: Image -> Maybe ImageAlias -> Acc -> Acc
enterStage Image {registryName, imageName} als acc@Acc {defaultShell, stages} =
  setShell inherited acc {inStage = True, current = unImageAlias <$> als}
  where
    inherited = case registryName of
      Nothing -> Map.findWithDefault defaultShell imageName stages
      Just _ -> defaultShell

setShell :: ShellInfo -> Acc -> Acc
setShell info acc@Acc {current, stages} =
  acc
    { shell = info,
      stages = maybe stages (\name -> Map.insert name info stages) current
    }

-- | The shell pragma only names the shell, so it does not change whether a
-- previous `SHELL` instruction has set pipefail. Before the first `FROM` it
-- applies to all stages.
shellPragma :: Bool -> Acc -> Acc
shellPragma nonPosix acc@Acc {inStage, shell, defaultShell}
  | inStage = setShell shell {nonPosix} acc
  | otherwise = acc {shell = shell {nonPosix}, defaultShell = defaultShell {nonPosix}}
