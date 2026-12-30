module Hadolint.Rule.DL3018Spec (spec) where

import Data.Default
import Data.Text as Text
import Helpers
import Test.Hspec

spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3018 - Pin versions in `apk add`." $ do
    it "apk add version pinning single" $ do
      ruleCatches "DL3018" "RUN apk add flex"
      onBuildRuleCatches "DL3018" "RUN apk add flex"
    it "apk add no version pinning single" $ do
      ruleCatchesNot "DL3018" "RUN apk add flex=2.6.4-r1"
      onBuildRuleCatchesNot "DL3018" "RUN apk add flex=2.6.4-r1"

    it "apk add tilde version pinning single" $ do
      ruleCatchesNot "DL3018" "RUN apk add --no-cache git~2.52.0"
      onBuildRuleCatchesNot "DL3018" "RUN apk add --no-cache git~2.52.0"

    it "apk add ~= and =~ version pinning" $ do
      ruleCatchesNot "DL3018" "RUN apk add --no-cache git~=2.52"
      ruleCatchesNot "DL3018" "RUN apk add --no-cache git=~2.52"
      onBuildRuleCatchesNot "DL3018" "RUN apk add --no-cache git~=2.52"
      onBuildRuleCatchesNot "DL3018" "RUN apk add --no-cache git=~2.52"

    it "apk add version pinned chained" $
      let dockerFile =
            [ "RUN apk add --no-cache flex=2.6.4-r1 \\",
              " && pip install -r requirements.txt"
            ]
       in do
            ruleCatchesNot "DL3018" $ Text.unlines dockerFile
            onBuildRuleCatchesNot "DL3018" $ Text.unlines dockerFile

    it "apk add version pinned regression" $
      let dockerFile =
            [ "RUN apk add --no-cache \\",
              "flex=2.6.4-r1 \\",
              "libffi=3.2.1-r3 \\",
              "python2=2.7.13-r1 \\",
              "libbz2=1.0.6-r5"
            ]
       in do
            ruleCatchesNot "DL3018" $ Text.unlines dockerFile
            onBuildRuleCatchesNot "DL3018" $ Text.unlines dockerFile

    it "apk add version pinned with fuzzy versions" $
      let dockerfile =
            Text.unlines
              [ "RUN apk add --no-cache \\",
                "  \"flex>=2.6.1-r1\" \\",
                "  \"libffi~3.2.1\" \\",
                "  \"python3<3.6.12-r2\" \\",
                "  \"libbz2=~1.0.6-r4\""
              ]
       in do
            ruleCatchesNot "DL3018" dockerfile
            onBuildRuleCatchesNot "DL3018" dockerfile

    it "apk add version pinned regression - one missed" $
      let dockerFile =
            [ "RUN apk add --no-cache \\",
              "flex=2.6.4-r1 \\",
              "libffi \\",
              "python2=2.7.13-r1 \\",
              "libbz2=1.0.6-r5"
            ]
       in do
            ruleCatches "DL3018" $ Text.unlines dockerFile
            onBuildRuleCatches "DL3018" $ Text.unlines dockerFile

    it "apk add virtual package" $
      let dockerFile =
            [ "RUN apk add \\",
              "--virtual build-dependencies \\",
              "python-dev=1.1.1 build-base=2.2.2 wget=3.3.3 \\",
              "&& pip install -r requirements.txt \\",
              "&& python setup.py install \\",
              "&& apk del build-dependencies"
            ]
       in do
            ruleCatchesNot "DL3018" $ Text.unlines dockerFile
            onBuildRuleCatchesNot "DL3018" $ Text.unlines dockerFile

    it "apk add with repository without equal sign" $
      let dockerFile =
            [ "RUN apk add --no-cache \\",
              "--repository https://nl.alpinelinux.org/alpine/edge/testing \\",
              "flow=0.78.0-r0"
            ]
       in do
            ruleCatchesNot "DL3018" $ Text.unlines dockerFile
            onBuildRuleCatchesNot "DL3018" $ Text.unlines dockerFile

    it "apk add with repository with equal sign" $
      let dockerFile =
            [ "RUN apk add --no-cache \\",
              "--repository=https://nl.alpinelinux.org/alpine/edge/testing \\",
              "flow=0.78.0-r0"
            ]
       in do
            ruleCatchesNot "DL3018" $ Text.unlines dockerFile
            onBuildRuleCatchesNot "DL3018" $ Text.unlines dockerFile

    it "apk add with repository (-X) without equal sign" $
      let dockerFile =
            [ "RUN apk add --no-cache \\",
              "-X https://nl.alpinelinux.org/alpine/edge/testing \\",
              "flow=0.78.0-r0"
            ]
       in do
            ruleCatchesNot "DL3018" $ Text.unlines dockerFile
            onBuildRuleCatchesNot "DL3018" $ Text.unlines dockerFile

    it "don't trigger when installing from .apk file" $ do
      ruleCatchesNot "DL3018" "RUN apk add mypackage-1.1.1.apk"
      onBuildRuleCatchesNot "DL3018" "RUN apk add mypackage-1.1.1.apk"
    it "not ok without version after an attached flag value" $ do
      ruleCatches "DL3018" "RUN apk add -t.deps curl"
      onBuildRuleCatches "DL3018" "RUN apk add -t.deps curl"
    it "ok when an option value is a separate argument" $ do
      ruleCatchesNot "DL3018" "RUN apk add --arch x86_64 curl=8.0"
      ruleCatchesNot "DL3018" "RUN apk --root /mnt add --keys-dir /etc/apk/keys curl=8.0"
      ruleCatchesNot "DL3018" "RUN apk add --timeout 60 -p /mnt curl=8.0"
      onBuildRuleCatchesNot "DL3018" "RUN apk add --arch x86_64 curl=8.0"
    it "not ok without version after an option value" $ do
      ruleCatches "DL3018" "RUN apk add --arch x86_64 curl"
      ruleCatches "DL3018" "RUN apk add -p/mnt curl"
      onBuildRuleCatches "DL3018" "RUN apk add --arch x86_64 curl"
    it "ok with a conflict constraint and a pinned package" $ do
      ruleCatchesNot "DL3018" "RUN apk add !pyc"
      ruleCatchesNot "DL3018" "RUN apk add --no-cache !pyc python3=3.11.3-r11"
      onBuildRuleCatchesNot "DL3018" "RUN apk add !pyc python3=3.11.3-r11"
    it "still checks unpinned packages alongside conflicts" $ do
      ruleCatches "DL3018" "RUN apk add !pyc python3"
      ruleCatches "DL3018" "RUN apk add curl !docs"
      onBuildRuleCatches "DL3018" "RUN apk add !pyc python3"
