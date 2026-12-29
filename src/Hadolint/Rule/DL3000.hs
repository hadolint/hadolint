module Hadolint.Rule.DL3000 (rule) where

import qualified Data.Char as Char
import qualified Data.Text as Text
import Hadolint.Rule
import Language.Docker.Syntax (Instruction (..))

rule :: Rule args
rule = simpleRule code severity message check
  where
    code = "DL3000"
    severity = DLErrorC
    message = "Use absolute WORKDIR"
    check (Workdir loc)
      | "$" `Text.isPrefixOf` dropQuotes loc = True
      | "/" `Text.isPrefixOf` dropQuotes loc = True
      | isWindowsAbsolute (dropQuotes loc) = True
      | otherwise = False
    check _ = True
{-# INLINEABLE rule #-}

isWindowsAbsolute :: Text.Text -> Bool
isWindowsAbsolute path =
  case Text.unpack (Text.take 2 path) of
    [drive, ':'] -> Char.isLetter drive
    _ -> False
