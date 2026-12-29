module Hadolint.Rule.DL3037 (rule) where

import qualified Data.Text as Text
import Hadolint.Rule
import qualified Hadolint.Shell as Shell
import Language.Docker.Syntax


rule :: Rule Shell.ParsedShell
rule = dl3037 <> onbuild dl3037
{-# INLINEABLE rule #-}

dl3037 :: Rule Shell.ParsedShell
dl3037 = simpleRule code severity message check
  where
    code = "DL3037"
    severity = DLWarningC
    message = "Specify version with `zypper install -y <package>=<version>`."

    check (Run (RunArgs args _)) = foldArguments (all versionFixed . zypperPackages) args
    check _ = True

    versionFixed package =
      "=" `Text.isInfixOf` package
        || ">=" `Text.isInfixOf` package
        || ">" `Text.isInfixOf` package
        || "<=" `Text.isInfixOf` package
        || "<" `Text.isInfixOf` package
        || ".rpm" `Text.isSuffixOf` package
{-# INLINEABLE dl3037 #-}

zypperPackages :: Shell.ParsedShell -> [Text.Text]
zypperPackages args =
  [ arg
    | cmd <- Shell.presentCommands args,
      Shell.cmdHasArgs "zypper" ["install", "in"] cmd,
      arg <- Shell.getArgsNoFlags (Shell.dropFlagArg flagsWithValue cmd),
      arg /= "install",
      arg /= "in"
  ]

-- | zypper options that take a value as a separate argument, which must not be
-- mistaken for a package (e.g. @--repo oss@). @-C@ and @-D@ are left out,
-- because they have no value after @install@.
flagsWithValue :: [Text.Text]
flagsWithValue =
  [ "c",
    "cache-dir",
    "config",
    "download",
    "from",
    "installroot",
    "p",
    "pkg-cache-dir",
    "plus-content",
    "plus-repo",
    "R",
    "r",
    "raw-cache-dir",
    "releasever",
    "repo",
    "reposd-dir",
    "root",
    "s",
    "servicesd-dir",
    "solv-cache-dir",
    "t",
    "table-style",
    "type",
    "userdata"
  ]
