module Hadolint.Rule.DL3060Spec (spec) where

import Data.Default
import qualified Data.Text as Text
import Helpers
import Test.Hspec


spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3060 - `yarn cache clean` missing after `yarn install`" $ do
    it "ok with non-yarn commands" $ do
      ruleCatchesNot "DL3060" "RUN foo"
      onBuildRuleCatchesNot "DL3060" "RUN foo"
    it "not ok with no cache clean" $ do
      ruleCatches "DL3060" "RUN yarn install foo"
      onBuildRuleCatches "DL3060" "RUN yarn install foo"
    it "ok with cache clean" $ do
      ruleCatchesNot "DL3060" "RUN yarn install bar && yarn cache clean"
      onBuildRuleCatchesNot "DL3060" "RUN yarn install bar && yarn cache clean"
    it "not ok with clean before install" $ do
      ruleCatches "DL3060" "RUN yarn cache clean && yarn install foo"

    it "looks at the last clean" $ do
      ruleCatchesNot "DL3060" "RUN yarn cache clean && yarn install && yarn cache clean"
      ruleCatchesNot "DL3060" "RUN yarn install && yarn cache clean && yarn install && yarn cache clean"
      ruleCatches "DL3060" "RUN yarn install && yarn cache clean && yarn install"
      onBuildRuleCatchesNot "DL3060" "RUN yarn cache clean && yarn install && yarn cache clean"
      onBuildRuleCatches "DL3060" "RUN yarn install && yarn cache clean && yarn install"

    it "ok with clean before install on a Yarn cache mount" $ do
      let line = "RUN --mount=type=cache,target=/root/.cache/yarn yarn cache clean && yarn install"
      ruleCatchesNot "DL3060" line
      onBuildRuleCatchesNot "DL3060" line
      ruleCatchesNot "DL3060" "RUN --mount=type=tmpfs,target=/home/node/.yarn/berry/ yarn cache clean && yarn install"

    it "ok with a mount at the Yarn Berry cache subdirectory" $
      ruleCatchesNot "DL3060" "RUN --mount=type=cache,target=/home/node/.yarn/berry/cache yarn install"

    it "not ok with clean before install on an unrelated mount" $ do
      ruleCatches "DL3060" "RUN --mount=type=cache,target=/root/.cache/yarn-old yarn cache clean && yarn install"
      ruleCatches "DL3060" "RUN --mount=type=tmpfs,target=/root/not.yarn/berry yarn cache clean && yarn install"
      ruleCatches "DL3060" "RUN --mount=type=cache,target=/tmp/other yarn cache clean && yarn install"

    it "ok when cache mount is used" $
      let line = "RUN --mount=type=cache,target=/root/.cache/yarn yarn install foobar"
      in do
        ruleCatchesNot "DL3060" line
        onBuildRuleCatchesNot "DL3060" line

    it "ok when tmpfs mount is used" $
      let line = "RUN --mount=type=tmpfs,target=/root/.cache/yarn yarn install foobar"
      in do
        ruleCatchesNot "DL3060" line
        onBuildRuleCatchesNot "DL3060" line

    it "ok when yarn berry cache mount is used" $
      let line = "RUN --mount=type=cache,target=/home/node/.yarn/berry yarn install foobar"
      in do
        ruleCatchesNot "DL3060" line
        onBuildRuleCatchesNot "DL3060" line

    it "not ok when cache mount is in wrong location" $
      let line = "RUN --mount=type=cache,target=/var/lib/foobar yarn install foobar"
      in do
        ruleCatches "DL3060" line
        onBuildRuleCatches "DL3060" line

    it "not ok when tmpfs mount is in wrong location" $
      let line = "RUN --mount=type=tmpfs,target=/var/lib/foobar yarn install foobar"
      in do
        ruleCatches "DL3060" line
        onBuildRuleCatches "DL3060" line

    it "not ok when yarn install is in last stage w/o yarn clean" $
      let dockerFile =
            Text.unlines
              [ "FROM node:lts-alpine as foo",
                "RUN hey!",
                "FROM scratch",
                "RUN yarn install"
              ]
       in do
            ruleCatches "DL3060" dockerFile
            onBuildRuleCatches "DL3060" dockerFile

    it "not ok when inheriting from stage with yarn install w/o yarn clean" $
      let dockerFile =
            Text.unlines
              [ "FROM node:lts-alpine as foo",
                "RUN yarn install",
                "FROM foo",
                "RUN hey!"
              ]
       in do
            ruleCatches "DL3060" dockerFile
            onBuildRuleCatches "DL3060" dockerFile

    it "ok when inheriting from stage with yarn cache clear" $
      let dockerFile =
            Text.unlines
              [ "FROM node:lts-alpine as foo",
                "RUN yarn install && yarn cache clean",
                "FROM foo",
                "RUN hey!"
              ]
       in do
            ruleCatchesNot "DL3060" dockerFile
            onBuildRuleCatchesNot "DL3060" dockerFile

    it "ok when omitting yarn cache clean in stage that is not reused later" $
      let dockerFile =
            Text.unlines
              [ "FROM node:lts-alpine as foo",
                "RUN yarn install foo",
                "FROM scratch",
                "RUN hey!"
              ]
       in do
            ruleCatchesNot "DL3060" dockerFile
            onBuildRuleCatches "DL3060" dockerFile

    it "ok with strict all-args matching for yarn cache clean" $
      let dockerFile =
            Text.unlines
              [ "RUN yarn install foo && yarn cache clean"
              ]
       in do
            ruleCatchesNot "DL3060" dockerFile
            onBuildRuleCatchesNot "DL3060" dockerFile

    it "not ok with strict all-args matching for yarn cache clean" $
      let dockerFile :: [Text.Text]
          dockerFile =
            [ "RUN yarn install foo && yarn cache",
              "RUN yarn install foo && yarn cache dir"
            ]
       in do
            mapM_ (ruleCatches "DL3060") dockerFile
            mapM_ (onBuildRuleCatches "DL3060") dockerFile

