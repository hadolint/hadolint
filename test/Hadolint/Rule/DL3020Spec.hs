module Hadolint.Rule.DL3020Spec (spec) where

import Data.Default
import qualified Data.Text as Text
import Helpers
import Test.Hspec


spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3020 - Use `COPY` instead of `ADD` for files and folders." $ do
    it "add for tar" $ ruleCatchesNot "DL3020" "ADD file.tar /usr/src/app/"
    it "add for gzip" $ ruleCatchesNot "DL3020" "ADD file.gz /usr/src/app/"
    it "add for bz2" $ ruleCatchesNot "DL3020" "ADD file.bz2 /usr/src/app/"
    it "add for xz" $ ruleCatchesNot "DL3020" "ADD file.xz /usr/src/app/"
    it "add for tgz" $ ruleCatchesNot "DL3020" "ADD file.tgz /usr/src/app/"
    it "add for url" $ ruleCatchesNot "DL3020" "ADD http://file.com /usr/src/app/"
    it "using add" $ ruleCatches "DL3020" "ADD file /usr/src/app/"
    it "warn for zip" $ ruleCatches "DL3020" "ADD file.zip /usr/src/app/"
    it "add for tgz with quotes" $ ruleCatchesNot "DL3020" "ADD \"file.tgz\" /usr/src/app/"
    it "add for url with quotes" $ ruleCatchesNot "DL3020" "ADD \"http://file.com\" /usr/src/app/"
    it "warn for zip with quotes" $ ruleCatches "DL3020" "ADD \"file.zip\" /usr/src/app/"

  describe "DL3020 - sources with unknown variables" $ do
    let catches = ruleCatches "DL3020" . Text.unlines
        catchesNot = ruleCatchesNot "DL3020" . Text.unlines

    it "accepts an ARG without a default" $
      catchesNot ["FROM scratch", "ARG SRC", "ADD $SRC /app"]
    it "accepts a quoted variable" $
      catchesNot ["FROM scratch", "ARG SRC", "ADD \"${SRC}\" /app"]
    it "accepts a variable that is not declared" $
      catchesNot ["FROM scratch", "ADD $SRC /app"]
    it "accepts an unknown part of a default" $
      catchesNot ["FROM scratch", "ARG BASE", "ARG SRC=$BASE/tool", "ADD $SRC /app"]
    it "accepts an unknown scheme" $
      catchesNot ["FROM scratch", "ADD http${S}://example.com/tool /opt/"]
    it "accepts an unknown end of a file name" $
      catchesNot ["FROM scratch", "ADD dist/app-$VERSION.tar.$COMPRESSION /opt/"]
    it "accepts an unknown end of a file name with a nested default" $
      catchesNot ["FROM scratch", "ADD dist/app.${EXT:-$DEFAULT_EXT} /opt/"]
    it "warns when the default is a file" $
      catches ["FROM scratch", "ARG SRC", "ADD ${SRC:-app.jar} /app.jar"]
    it "warns when only one of the sources is unknown" $
      catches ["FROM scratch", "ADD $SRC app.jar /opt/"]
    it "warns when an unknown value can't make it a URL or an archive" $
      catches ["FROM scratch", "ADD target/app-${VERSION}.jar /app.jar"]
    it "warns when an unknown value without braces can't make it a URL or an archive" $
      catches ["FROM scratch", "ADD target/$NAME.jar /app.jar"]
