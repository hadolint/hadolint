module Hadolint.Rule.DL3026 (rule) where

import Data.Char (isDigit)
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.String (IsString (..))
import Data.Text (Text, breakOn, drop, dropEnd, intercalate, isInfixOf, isPrefixOf, isSuffixOf, pack, splitOn, unpack)
import Data.Text qualified as Text
import Hadolint.Rule
import Language.Docker.Syntax

rule :: Set.Set Registry -> Rule args
rule allowed = customRule check (emptyState Set.empty)
  where
    code = "DL3026"
    severity = DLErrorC
    message =
      "Use only an allowed registry"
        <> allowedRegistriesSuffix
        <> " in the FROM image"
      where
        allowedRegistriesSuffix
          | Set.null allowed = ""
          | otherwise =
              " (" <> intercalate ", " (map unRegistry (Set.toList allowed)) <> ")"

    check line st (From BaseImage {image, alias}) =
      let newState = st |> modify (Set.insert alias)
       in if doCheck (state st) image
            then newState
            else newState |> addFail CheckFailure {..}
    check line st (Copy _ (CopyFlags _ _ _ _ (CopySource src) _))
      | Text.all isDigit src = st -- the number of a stage, not an image
      | doCheck (state st) (fromString (Data.Text.unpack src)) = st
      | otherwise = st |> addFail CheckFailure {..}
    check line st (Run (RunArgs _ (RunFlags m _ _))) =
      if null $ Set.filter (not . checkMount st) m
        then st
        else st |> addFail CheckFailure {..}
    check _ st _ = st

    checkMount st (CacheMount (CacheOpts _ _ _ _ fi _ _ _ _)) =
      let img = fromString $ unpack $ Maybe.fromMaybe "scratch" fi
       in doCheck (state st) img
    checkMount st (BindMount (BindOpts _ _ fi _ _)) =
      let img = fromString $ unpack $ Maybe.fromMaybe "scratch" fi
       in doCheck (state st) img
    checkMount _ _ = True

    doCheck st img = Set.member (toImageAlias img) st || Set.null allowed || isAllowed img

    toImageAlias = Just . ImageAlias . imageName
    isAllowed Image {registryName = Just registry, imageName} =
      isRegistryAllowed (unRegistry registry) imageName
    isAllowed Image {registryName = Nothing, imageName} =
      imageName == "scratch"
        || isRegistryAllowed "docker.io" imageName
        || isRegistryAllowed "hub.docker.com" imageName

    isRegistryAllowed registry name =
      any (\p -> matchImage (unRegistry p) registry name) allowed
{-# INLINEABLE rule #-}

-- | Whether an image is covered by a trusted registry. The trusted registry can
-- have a path (e.g. @gcr.io/distroless@), and then only the images below that
-- path are covered.
matchImage :: Text -> Text -> Text -> Bool
matchImage allow registry name
  | "/" `isInfixOf` allow = matchRegistry host registry && any (matchPath path) names
  | otherwise = matchRegistry allow registry
  where
    (host, slashAndPath) = breakOn "/" allow
    path = Data.Text.drop 1 slashAndPath
    -- Docker Hub's official images are in the namespace `library`.
    names
      | registry `elem` ["docker.io", "hub.docker.com"] && not ("/" `isInfixOf` name) =
          [name, "library/" <> name]
      | otherwise = [name]

-- | Match whole path components, so that @distroless@ does not cover
-- @distroless-fake/base@. A trailing @*@ matches any rest.
matchPath :: Text -> Text -> Bool
matchPath allow name
  | "*" `isSuffixOf` allow = Data.Text.dropEnd 1 allow `isPrefixOf` name
  | otherwise = components allow `List.isPrefixOf` components name
  where
    components = filter (not . Text.null) . splitOn "/"

matchRegistry :: Text -> Text -> Bool
matchRegistry allow registry
  | allow == star = True
  | star `isPrefixOf` allow = Data.Text.drop 1 allow `isSuffixOf` registry
  | star `isSuffixOf` allow = Data.Text.dropEnd 1 allow `isPrefixOf` registry
  | otherwise = registry == allow
  where
    star = pack "*"
