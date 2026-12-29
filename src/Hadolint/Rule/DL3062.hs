module Hadolint.Rule.DL3062 (rule) where

import Data.Text qualified as Text
import Hadolint.Rule
import Hadolint.Shell qualified as Shell
import Language.Docker.Syntax

rule :: Rule Shell.ParsedShell
rule = dl3062 <> onbuild dl3062
{-# INLINEABLE rule #-}

dl3062 :: Rule Shell.ParsedShell
dl3062 = simpleRule code severity message check
  where
    code = "DL3062"
    severity = DLWarningC
    message = "Pin versions in go. Instead of `go install <package>` use `go install <package>@<version>`"

    check (Run (RunArgs args _)) = foldArguments (all checkGoPackageVersion . goPackageCommand) args
    check _ = True
{-# INLINEABLE dl3062 #-}

goPackageCommand :: Shell.ParsedShell -> [Text.Text]
goPackageCommand args
  | not . null $ runGoPackage args = runGoPackage args
  | not . null $ getGoPackage args = getGoPackage args
  | otherwise = []

runGoPackage :: Shell.ParsedShell -> [Text.Text]
runGoPackage args =
  [ arg
  | cmd <- Shell.presentCommands args,
    Shell.cmdsHaveArgs ["go"] ["run"] cmd,
    (idx, arg) <- enum $ withoutOptions (Shell.getArgs cmd),
    arg /= "run" && idx <= 1, -- everything after the package name is an argument to the go program
    not (".go" `Text.isSuffixOf` arg) -- `go run` takes these as source files, not as packages
  ]
  where
    enum :: [Text.Text] -> [(Integer, Text.Text)]
    enum = zip [0 ..]

getGoPackage :: Shell.ParsedShell -> [Text.Text]
getGoPackage args =
  [ arg
  | cmd <- Shell.presentCommands args,
    Shell.cmdsHaveArgs ["go"] ["install", "get"] cmd,
    arg <- withoutOptions (Shell.getArgs cmd),
    arg `notElem` ["install", "get", "tool"]
  ]

-- | The arguments that are neither an option nor the value of one.
withoutOptions :: [Text.Text] -> [Text.Text]
withoutOptions [] = []
withoutOptions (x : xs)
  | takesValue x = withoutOptions (drop 1 xs)
  | "-" `Text.isPrefixOf` x = withoutOptions xs
  | otherwise = x : withoutOptions xs

-- | Whether the argument after an option is its value. Go options have one or
-- two dashes. With an equal sign, the value is part of the option.
takesValue :: Text.Text -> Bool
takesValue option =
  "-" `Text.isPrefixOf` option
    && Text.dropWhile (== '-') option `elem` optionsWithValue

optionsWithValue :: [Text.Text]
optionsWithValue =
  [ "C",
    "asmflags",
    "buildmode",
    "compiler",
    "covermode",
    "coverpkg",
    "exec",
    "gccgoflags",
    "gcflags",
    "installsuffix",
    "ldflags",
    "mod",
    "modfile",
    "overlay",
    "p",
    "pgo",
    "pkgdir",
    "tags",
    "toolexec"
  ]

hasVersionSymbol :: Text.Text -> Bool
hasVersionSymbol package = "@" `Text.isInfixOf` package

isTagsVersion :: Text.Text -> Bool
isTagsVersion package =
  or [("@" <> tag) `Text.isSuffixOf` package | tag <- ["latest", "none"]]

isLocalPath :: Text.Text -> Bool
isLocalPath p =
  p == "."
    || "/" `Text.isPrefixOf` p
    || "." `Text.isPrefixOf` p

checkGoPackageVersion :: Text.Text -> Bool
checkGoPackageVersion package =
  isLocalPath package
    || hasVersionSymbol package
      && not (isTagsVersion package)
