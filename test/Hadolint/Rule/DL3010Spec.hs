module Hadolint.Rule.DL3010Spec (spec) where

import Data.Default
import Data.Text as Text
import Helpers
import Test.Hspec


spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3010 - Use `ADD` for extracting archives into an image" $ do
    it "catch: copy archive then extract 1" $
      let dockerFile =
            [ "COPY packaged-app.tar /usr/src/app",
              "RUN tar -xf /usr/src/app/packaged-app.tar"
            ]
      in do
        ruleCatches "DL3010" $ Text.unlines dockerFile
    it "catch: copy archive then extract 2" $
      let dockerFile =
            [ "COPY packaged-app.tar /usr/src/app",
              "WORKDIR /usr/src/app",
              "RUN foo bar && echo something && tar -xf packaged-app.tar"
            ]
      in do
        ruleCatches "DL3010" $ Text.unlines dockerFile
    it "catch: copy archive then extract 3" $
      let dockerFile =
            [ "COPY foo/bar/packaged-app.tar /foo.tar",
              "RUN tar -xf /foo.tar"
            ]
      in do
        ruleCatches "DL3010" $ Text.unlines dockerFile
    it "catch: copy archive then extract windows paths 1" $
      let dockerFile =
            [ "COPY build\\foo\\bar.tar.gz \"C:\\Program Files\\Foo\"",
              "RUN tar -xf \"C:\\Program Files\\Foo\\bar.tar.gz\""
            ]
      in do
        ruleCatches "DL3010" $ Text.unlines dockerFile
    it "catch: copy archive then extract windows paths 2" $
      let dockerFile =
            [ "COPY build\\foo\\bar.tar.gz \"C:\\Program Files\\foo.tar.gz\"",
              "RUN tar -xf foo.tar.gz"
            ]
      in do
        ruleCatches "DL3010" $ Text.unlines dockerFile
    it "ignore: copy archive without extract" $
      let dockerFile =
            [ "COPY packaged-app.tar /usr/src/app",
              "FROM debian:11 as newstage"
            ]
      in do
        ruleCatchesNot "DL3010" $ Text.unlines dockerFile
    it "ignore: non archive" $
      ruleCatchesNot "DL3010" "COPY package.json /usr/src/app"
    it "ignore: copy from previous stage" $
      ruleCatchesNot "DL3010"
        "COPY --from=builder /usr/local/share/some.tar /opt/some.tar"
    let tar flags = "FROM scratch\nCOPY app.tar /tmp/\nRUN tar " <> flags <> " /tmp/app.tar"
    it "ignore: listing an archive with exclusions" $ do
      ruleCatchesNot "DL3010" (tar "--exclude=cache -tf")
      ruleCatchesNot "DL3010" (tar "--exclude cache -tf")
      ruleCatchesNot "DL3010" (tar "-X --ge -tf")
    it "ignore: x in a directory argument" $
      ruleCatchesNot "DL3010" (tar "-C/tmp/x -tf")
    it "catch: extraction with short options" $ do
      ruleCatches "DL3010" (tar "--exclude=cache -xf")
      ruleCatches "DL3010" (tar "-Gxf")
    it "catch: long extraction options" $ do
      ruleCatches "DL3010" (tar "--extract -f")
      ruleCatches "DL3010" (tar "--extr -f")
      ruleCatches "DL3010" (tar "--get -f")
    it "catch: traditional extraction" $ do
      ruleCatches "DL3010" (tar "xf")
      ruleCatches "DL3010" "FROM scratch\nCOPY app.tar.gz /tmp/\nRUN tar xzf /tmp/app.tar.gz"
    it "catch: extraction before an unresolved option" $
      ruleCatches "DL3010" "FROM scratch\nCOPY app.tar /tmp/\nRUN verbose=v && tar x${verbose}f /tmp/app.tar"
    it "ignore: traditional listing of a member containing x" $
      ruleCatchesNot "DL3010" (tar "tf" <> " index")
