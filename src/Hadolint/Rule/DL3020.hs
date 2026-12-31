module Hadolint.Rule.DL3020 (rule) where

import Data.Foldable (toList)
import qualified Data.Text as Text
import Hadolint.Rule
import Hadolint.Variables (isNameChar)
import Language.Docker.Syntax

rule :: Rule args
rule = simpleRule code severity message check
  where
    code = "DL3020"
    severity = DLErrorC
    message = "Use COPY instead of ADD for files and folders"

    check (Add (AddArgs srcs _) _) =
      and [mayBeArchive src || mayBeUrl src | SourcePath path <- toList srcs, let src = dropQuotes path]
    check _ = True
{-# INLINEABLE rule #-}

-- | Whether the source is a URL, or can be one, depending on a variable whose
-- value is not known.
mayBeUrl :: Text.Text -> Bool
mayBeUrl path = any matches ["https://", "http://"]
  where
    (start, unknown) = Text.breakOn "$" path
    matches proto =
      proto `Text.isPrefixOf` start
        || not (Text.null unknown) && start `Text.isPrefixOf` proto

-- | Whether the source is an archive, or can be one, depending on a variable
-- whose value is not known.
mayBeArchive :: Text.Text -> Bool
mayBeArchive path = any matches archiveFileFormatExtensions
  where
    matches extension =
      extension `Text.isSuffixOf` path
        || maybe False (`Text.isSuffixOf` extension) (textAfterLastVariable path)

textAfterLastVariable :: Text.Text -> Maybe Text.Text
textAfterLastVariable path
  | Text.null before = Nothing
  | "}" `Text.isInfixOf` after = Just (Text.takeWhileEnd (/= '}') after)
  | otherwise = Just (Text.dropWhile isNameChar after)
  where
    (before, after) = Text.breakOnEnd "$" path
