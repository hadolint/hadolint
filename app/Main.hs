module Main where

import Control.Monad (when)
import Data.Default
import Hadolint (OutputFormat (..), write, DLSeverity (..))
import Hadolint.Config
import Prettyprinter
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Sequence as Seq
import qualified Hadolint
import qualified Hadolint.Rule as Rule
import Options.Applicative
  ( execParser,
    fullDesc,
    header,
    helper,
    info,
    progDesc
  )
-- version from hadolint.cabal file
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPrint, hPutStr, stderr)


noFailure :: Hadolint.Result s e -> DLSeverity -> Bool
noFailure (Hadolint.Result _ Seq.Empty Seq.Empty) _ = True
noFailure (Hadolint.Result _ Seq.Empty fails) cutoff =
  Seq.null (Seq.filter (\f -> Rule.severity f <= cutoff) fails)
noFailure _ _ = False

exitProgram ::
  Foldable f =>
  Configuration ->
  f (Hadolint.Result s e) ->
  IO ()
exitProgram conf res
  | noFail conf = exitSuccess
  | CodeclimateJson `elem` formats conf = exitSuccess
  | Codacy `elem` formats conf = exitSuccess
  | all (`noFailure` failureThreshold conf) res = exitSuccess
  | otherwise = exitFailure

runLint ::
  CommandlineConfig ->
  Configuration ->
  IO ()
runLint CommandlineConfig {dockerfiles = []} _ =
  putStrLn "Please provide a Dockerfile" >> exitFailure
runLint cmd conf = do
  let files = NonEmpty.fromList $ dockerfiles cmd
      filePathInReport = filePathInReportOption cmd
      destinations = output cmd
  res <- Hadolint.lintIO conf files
  write destinations (formats conf) (noColor conf) filePathInReport res
  exitProgram conf res

main :: IO ()
main = do
  invokedWith <- execParser opts
  when (showVersion invokedWith) $ putStrLn Hadolint.getVersion >> exitSuccess
  fromEnvironment <- getConfigFromEnvironment
  let fromCommandline = configuration invokedWith
  eitherFromConfigfile <- getConfigFromFile
    (configFile invokedWith) (Just True == partialVerbose fromCommandline)
  fromConfigfile <- case eitherFromConfigfile of
    Left err -> hPutStr stderr err >> exitFailure
    Right conf -> pure conf

  let runningConfig =
        applyPartialConfiguration
          def
          ( fromEnvironment <> fromConfigfile <> fromCommandline )

  when (verbose runningConfig) (hPrint stderr (pretty runningConfig))
  runLint invokedWith runningConfig
  where
    opts =
      info
        ( helper <*> parseCommandline )
        ( fullDesc
            <> header "hadolint - Dockerfile Linter written in Haskell"
            <> progDesc "Lint Dockerfile for errors and best practices"
        )
