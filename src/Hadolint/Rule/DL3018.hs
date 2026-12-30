module Hadolint.Rule.DL3018 (rule) where

import Data.Text qualified as Text
import Hadolint.Rule
import Hadolint.Shell (ParsedShell)
import Hadolint.Shell qualified as Shell
import Language.Docker.Syntax

rule :: Rule ParsedShell
rule = dl3018 <> onbuild dl3018
{-# INLINEABLE rule #-}

dl3018 :: Rule ParsedShell
dl3018 = simpleRule code severity message check
  where
    code = "DL3018"
    severity = DLWarningC
    message =
      "Pin versions in apk add. Instead of `apk add <package>` \
      \use `apk add <package>=<version>`"
    check (Run (RunArgs args _)) =
      foldArguments
        ( \as ->
            and
              [ versionFixed p || packageFile p
              | p <- apkAddPackages as
              ]
        )
        args
    check _ = True
    versionFixed package = any (`Text.isInfixOf` package) ["=", "~", ">", "<"]
    packageFile package = ".apk" `Text.isSuffixOf` package
{-# INLINEABLE dl3018 #-}

apkAddPackages :: ParsedShell -> [Text.Text]
apkAddPackages args =
  [ arg
  | cmd <- Shell.presentCommands args,
    Shell.cmdHasArgs "apk" ["add"] cmd,
    arg <- Shell.getArgsNoFlags (Shell.dropFlagArg flagsWithValue cmd),
    arg /= "add",
    not ("!" `Text.isPrefixOf` arg)
  ]

-- | apk options that take a value as a separate argument, which must not be
-- mistaken for a package (e.g. @--arch x86_64@).
flagsWithValue :: [Text.Text]
flagsWithValue =
  [ "arch",
    "cache-dir",
    "cache-max-age",
    "keys-dir",
    "p",
    "preupgrade-depends",
    "progress-fd",
    "repositories-file",
    "repository",
    "repository-config",
    "root",
    "t",
    "timeout",
    "uvol-manager",
    "virtual",
    "wait",
    "X"
  ]
