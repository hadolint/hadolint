module Hadolint.Formatter.EncodingSpec (spec) where

import Control.Exception (bracket, finally)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Sequence qualified as Seq
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import GHC.IO.Encoding (getLocaleEncoding, setLocaleEncoding)
import Hadolint (CheckFailure (..), DLSeverity (..), OutputFormat (..), write)
import Hadolint.Formatter.Format (Result (..))
import Language.Docker.Parser (DockerfileError)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, hGetEncoding, hSetEncoding, latin1, openTempFile, stdout)
import System.IO.Silently (capture)
import Test.Hspec

-- Latin-1 has the \233 in the first file name, but not the \1513.
spec :: SpecWith ()
spec =
  describe "Formatter: characters outside the locale encoding" $
    forM_ ([(TTY, ttyReport), (Gnu, gnuReport)] :: [(OutputFormat, String -> String)]) $
      \(format, report) -> do
        it (show format <> " replaces them on stdout and keeps the rest") $ do
          (output, _) <- withLatin1Locale $ capture (write [] [format] True Nothing results)
          output `shouldBe` report "caf\233-?"

        it (show format <> " writes them as UTF-8 to a file") $ do
          output <- withLatin1Locale $ withTempFile $ \path -> do
            write [path] [format] True Nothing results
            Text.decodeUtf8 <$> ByteString.readFile path
          filter (/= '\r') (Text.unpack output) `shouldBe` report "caf\233-\1513"

results :: [Result Text.Text DockerfileError]
results = [Result name Seq.empty failures | name <- ["caf\233-\1513", "last"]]
  where
    failures = Seq.singleton (CheckFailure "DL2001" DLInfoC "test" 1)

ttyReport :: String -> String
ttyReport name = unlines [name <> ":1 DL2001 info: test", "last:1 DL2001 info: test"]

gnuReport :: String -> String
gnuReport name =
  unlines
    [ "hadolint:" <> name <> ":1: DL2001 info: test",
      "hadolint:last:1: DL2001 info: test"
    ]

withLatin1Locale :: IO a -> IO a
withLatin1Locale action = do
  stdoutEncoding <- hGetEncoding stdout
  bracket getLocaleEncoding setLocaleEncoding (const (setLocaleEncoding latin1 >> action))
    -- `capture` gives stdout the locale encoding when it is done
    `finally` mapM_ (hSetEncoding stdout) stdoutEncoding

withTempFile :: (FilePath -> IO a) -> IO a
withTempFile action = do
  dir <- getTemporaryDirectory
  (path, handle) <- openTempFile dir "hadolint"
  hClose handle
  action path `finally` removeFile path
