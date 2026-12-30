module Hadolint.Config.Configfile
  ( getConfigFromFile,
  )
where

import Control.Exception (IOException, catch)
import Control.Monad (filterM, when)
import Data.ByteString qualified as Bytes
import Data.Maybe (fromMaybe, listToMaybe)
import Data.YAML as Yaml
import Hadolint.Config.Configuration (PartialConfiguration (..))
import System.Directory
  ( XdgDirectory (..),
    doesFileExist,
    getAppUserDataDirectory,
    getCurrentDirectory,
    getUserDocumentsDirectory,
    getXdgDirectory,
  )
import System.FilePath ((</>))
import System.IO (hPrint, stderr)

getConfigFromFile ::
  Maybe FilePath -> Bool -> IO (Either String PartialConfiguration)
getConfigFromFile maybeExplicitPath verbose = do
  maybePath <- getConfig maybeExplicitPath
  when verbose $ hPrint stderr $ getFilePathDescription maybePath
  case maybePath of
    Nothing -> return $ Right mempty
    Just path -> readConfig path

readConfig :: FilePath -> IO (Either String PartialConfiguration)
readConfig path = do
  contents <- Bytes.readFile path
  return $ case Yaml.decodeStrict contents of
    Left (_, err) -> Left (formatError err path)
    -- An empty file, or one with only comments, configures nothing.
    Right [] -> Right mempty
    Right [config] -> Right (fromMaybe mempty config)
    Right _ -> Left (formatError "It has more than one YAML document" path)

getFilePathDescription :: Maybe FilePath -> String
getFilePathDescription Nothing =
  "No configuration was specified. Using default configuration"
getFilePathDescription (Just filepath) = "Configuration file used: " ++ filepath

formatError :: String -> String -> String
formatError err config =
  Prelude.unlines
    [ "Error parsing your config file in  '" ++ config ++ "':",
      "It should contain one of the keys 'override', 'ignored'",
      "or 'trustedRegistries'. For example:\n",
      "ignored:",
      "\t- DL3000",
      "\t- SC1099\n\n",
      "The key 'override' should contain only lists with names 'error',",
      "'warning', 'info' or 'style', which each name rules to override the",
      "severity on. For example:\n",
      "override:",
      "\terror:",
      "\t\t- DL3008\n\n",
      "The key 'trustedRegistries' should contain the names of the allowed",
      "docker registries:\n",
      "trustedRegistries:",
      "\t- docker.io",
      "\t- my-company.com",
      "",
      err
    ]

-- | Gets the configuration file which Hadolint uses
getConfig :: Maybe FilePath -> IO (Maybe FilePath)
getConfig maybeConfig =
  case maybeConfig of
    Nothing -> findConfig
    _ -> return maybeConfig

-- | If no configuration file path was given on the command line, Hadolint
-- searches these locations or their equivalents on MacOS/Windows:
--  - $(pwd)/.hadolint.{yaml|yml}
--  - $HOME/.config/hadolint.{yaml|yml}
--  - $HOME/.hadolint/{hadolint|config}.{yaml|yml}
--  - $HOME/.hadolint.{yaml|yml}
-- The first file found is used, all other are ignored.
findConfig :: IO (Maybe FilePath)
findConfig = do
  filesInCWD <-
    traverse
      (\filePath -> (</> filePath) <$> getCurrentDirectory)
      hiddenConfigs
  filesInXdgConfig <- homeLookup $ traverse (getXdgDirectory XdgConfig) visibleConfigs
  filesInAppData <-
    homeLookup $
      traverse
        (\fp -> (</> fp) <$> getAppUserDataDirectory "hadolint")
        (visibleConfigs <> moreConfigs)
  filesInHome <-
    homeLookup $
      traverse
        (\fp -> (</> fp) <$> getUserDocumentsDirectory)
        hiddenConfigs
  listToMaybe
    <$> filterM
      doesFileExist
      (filesInCWD <> filesInXdgConfig <> filesInAppData <> filesInHome)
  where
    hiddenConfigs = [".hadolint.yaml", ".hadolint.yml"]
    visibleConfigs = ["hadolint.yaml", "hadolint.yml"]
    moreConfigs = ["config.yaml", "config.yml"]

-- | A lookup that depends on the home directory.
--
-- Not every host provides one. Under WASI there is no home unless the host sets
-- @HOME@ (and a real @getEffectiveUserID@ behind it), and these calls throw
-- rather than return nothing; the same is true of a container with no @HOME@.
-- That is not an error: it means there is no config file there, and the
-- current-directory lookup above still applies.
homeLookup :: IO [FilePath] -> IO [FilePath]
homeLookup action = action `catch` ignoreMissingHome
  where
    ignoreMissingHome :: IOException -> IO [FilePath]
    ignoreMissingHome _ = pure []
