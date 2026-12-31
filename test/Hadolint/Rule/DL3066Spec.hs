module Hadolint.Rule.DL3066Spec (spec) where

import Data.Default
import Data.Text qualified as Text
import Helpers
import Test.Hspec

spec :: SpecWith ()
spec = do
  let ?config = def
  let rule = "DL3066"

  describe "DL3066 Non-numeric user-id may not be resolvable by host system" $ do
    it "ok: numeric UID" $ do
      let dockerfile = Text.unlines ["FROM foo:bar", "USER 1234"]
      ruleCatchesNot rule dockerfile

    it "ok: numeric UID and GID" $ do
      let dockerfile = Text.unlines ["FROM foo:bar", "USER 1234:5678"]
      ruleCatchesNot rule dockerfile

    it "not ok: non-numeric UID" $ do
      let dockerfile = Text.unlines ["FROM foo:bar", "USER foobar"]
      ruleCatches rule dockerfile

    it "not ok: non-numeric UID and GID" $ do
      let dockerfile = Text.unlines ["FROM foo:bar", "USER foobar:barfoo"]
      ruleCatches rule dockerfile

    it "ok: UID is non-numeric, but is a defined ARG" $ do
      let dockerfile = Text.unlines ["ARG APP_UID", "FROM foobar:barfoo", "USER ${APP_UID}"]
       in ruleCatchesNot rule dockerfile

    it "ok: UID is non-numeric in any but last build stage" $ do
      let dockerfile =
            Text.unlines
              [ "FROM foo:bar AS build",
                "USER foobar",
                "FROM foobar:barfoo",
                "USER 1234"
              ]
       in ruleCatchesNot rule dockerfile

    it "not ok: UID is numeric not in last build stage" $ do
      let dockerfile =
            Text.unlines
              [ "FROM foo:bar AS build",
                "USER 1234",
                "FROM foobar:barfoo",
                "USER foobar"
              ]
       in ruleCatches rule dockerfile

    it "ok: UID is non-numeric but USER with numeric UID follows" $ do
      let dockerfile =
            Text.unlines
              [ "FROM foo:bar",
                "USER foobar",
                "USER 1234"
              ]
       in ruleCatchesNot rule dockerfile

    it "not ok: UID is numeric but USER with non-numeric UID follows" $ do
      let dockerfile =
            Text.unlines
              [ "FROM foo:bar",
                "USER 1234",
                "USER foobar"
              ]
       in ruleCatches rule dockerfile
    it "ok: UID and GID are non-numeric, but are defined ENVs" $ do
      ruleCatchesNot rule "ENV APP_UID=1000\nUSER $APP_UID"
      ruleCatchesNot rule "ENV USER_UID=1000 USER_GID=1000\nUSER ${USER_UID}:${USER_GID}"
      onBuildRuleCatchesNot rule "ENV APP_UID=1000\nUSER $APP_UID"
    it "not ok: UID is a variable that isn't defined" $ do
      ruleCatches rule "ENV APP_UID=1000\nUSER $OTHER_UID"
      onBuildRuleCatches rule "ENV APP_UID=1000\nUSER $OTHER_UID"
    it "not ok: unbraced UID variable extends an ARG name" $
      ruleCatches rule "FROM scratch\nARG APP_UID\nUSER \"$APP_UID_OTHER\""
    it "not ok: unbraced UID variable extends an ENV name" $
      ruleCatches rule "FROM scratch\nENV APP_UID=1000\nUSER $APP_UID2"
    it "not ok: a declared group does not make the user numeric" $ do
      ruleCatches rule "FROM scratch\nARG APP_GID\nUSER app:${APP_GID}"
      ruleCatches rule "FROM scratch\nARG APP_GID\nUSER $OTHER_UID:$APP_GID"
    it "ok: a declared or numeric UID with a group" $ do
      ruleCatchesNot rule "FROM scratch\nARG APP_UID\nUSER ${APP_UID}:staff"
      ruleCatchesNot rule "FROM scratch\nARG APP_GID\nUSER 1000:${APP_GID}"
    it "not ok: empty UID before a group" $
      ruleCatches rule "FROM scratch\nUSER :staff"
    it "not ok: the UID default belongs to an unrelated stage" $
      ruleCatches rule "FROM alpine:3 AS build\nARG APP_UID=1000\nFROM alpine:3\nUSER ${APP_UID:-app}"
    it "ok: a declared UID inside an unresolved default" $
      ruleCatchesNot rule "FROM scratch\nARG DEFAULT_UID\nUSER ${APP_UID:-${DEFAULT_UID}}:staff"
    it "not ok: a declared group after an unresolved default" $
      ruleCatches rule "FROM scratch\nARG APP_GID\nUSER ${APP_UID:-app}:${APP_GID}"
    it "ok: a quoted brace does not cut off a declared UID" $
      ruleCatchesNot rule "FROM scratch\nARG APP_UID\nUSER ${UNSET:+\"}:\"}${APP_UID}:staff"
