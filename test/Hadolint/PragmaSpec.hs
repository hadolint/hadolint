module Hadolint.PragmaSpec (spec) where

import Data.Default
import Helpers
import Test.Hspec
import qualified Data.Text as Text


spec :: SpecWith ()
spec = do
  let ?config = def

  describe "Rules can be ignored with inline comments" $ do

    it "ignores single rule" $
      let dockerFile =
            [ "FROM ubuntu",
              "# hadolint ignore=DL3002",
              "USER root"
            ]
       in ruleCatchesNot "DL3002" $ Text.unlines dockerFile

    it "ignores only the given rule" $
      let dockerFile =
            [ "FROM scratch",
              "# hadolint ignore=DL3001",
              "USER root"
            ]
       in ruleCatches "DL3002" $ Text.unlines dockerFile

    it "ignores only the given rule, when multiple passed" $
      let dockerFile =
            [ "FROM scratch",
              "# hadolint ignore=DL3001,DL3002",
              "USER root"
            ]
       in ruleCatchesNot "DL3002" $ Text.unlines dockerFile

    it "ignores the rule only if directly above the instruction" $
      let dockerFile =
            [ "# hadolint ignore=DL3001,DL3002",
              "FROM ubuntu",
              "USER root"
            ]
       in ruleCatches "DL3002" $ Text.unlines dockerFile

    it "won't ignore the rule if passed invalid rule names" $
      let dockerFile =
            [ "FROM scratch",
              "# hadolint ignore=crazy,DL3002",
              "USER root"
            ]
       in ruleCatches "DL3002" $ Text.unlines dockerFile

    it "ignores multiple rules correctly, even with some extra whitespace" $
      let dockerFile =
            [ "FROM node as foo",
              "# hadolint ignore=DL3023, DL3021",
              "COPY --from=foo bar baz ."
            ]
       in do
            ruleCatchesNot "DL3023" $ Text.unlines dockerFile
            ruleCatchesNot "DL3021" $ Text.unlines dockerFile

  describe "Rules can be ignored per stage with stage ignore pragma" $ do
    it "ignore single rule" $
      let dockerfile =
            [ "# hadolint stage ignore=DL3011",
              "FROM ubuntu",
              "EXPOSE 80000"
            ]
       in ruleCatchesNot "DL3011" $ Text.unlines dockerfile

    it "stage ignore rule, but catch it in different stage 1" $
      let dockerfile =
            [ "# hadolint stage ignore=DL3011",
              "FROM ubuntu",
              "EXPOSE 80000",
              "FROM ubuntu",
              "EXPOSE 80000"
            ]
       in ruleCatches "DL3011" $ Text.unlines dockerfile

    it "stage ignore rule, but catch it in different stage 2" $
      let dockerfile =
            [ "FROM ubuntu",
              "EXPOSE 80000",
              "# hadolint stage ignore=DL3011",
              "FROM ubuntu",
              "EXPOSE 80000"
            ]
       in ruleCatches "DL3011" $ Text.unlines dockerfile

    it "ignore multiple rules" $
      let dockerfile =
            [ "# hadolint stage ignore=DL3011,DL3002",
              "FROM ubuntu",
              "USER root",
              "EXPOSE 80000"
            ]
       in do
            ruleCatchesNot "DL3012" $ Text.unlines dockerfile
            ruleCatchesNot "DL3011" $ Text.unlines dockerfile

    it "ignore a rule on the FROM instruction of the stage" $
      let dockerfile =
            [ "# hadolint stage ignore=DL3006",
              "FROM ubuntu"
            ]
       in ruleCatchesNot "DL3006" $ Text.unlines dockerfile

    it "catch a rule on the FROM instruction after an ignoring stage" $
      let dockerfile =
            [ "# hadolint stage ignore=DL3006",
              "FROM ubuntu:24.04",
              "FROM debian"
            ]
       in ruleCatches "DL3006" $ Text.unlines dockerfile

  describe "Rules can be ignored globally with global ignore pragma" $ do

    it "ignores single rule" $
      let dockerFile =
            [ "# hadolint global ignore=DL3002",
              "FROM ubuntu",
              "USER root"
            ]
       in ruleCatchesNot "DL3002" $ Text.unlines dockerFile

    it "ignores multiple rules correctly, even with some extra whitespace" $
      let dockerFile =
            [ "# hadolint global ignore = DL3023 , DL3021",
              "FROM node as foo",
              "COPY --from=foo bar baz ."
            ]
       in do
            ruleCatchesNot "DL3023" $ Text.unlines dockerFile
            ruleCatchesNot "DL3021" $ Text.unlines dockerFile

  describe "A comment can follow in the same line as a pragma" $ do

    it "pragma followed just by space" $
      let dockerFile =
            [ "FROM ubuntu",
              "# hadolint ignore=DL3002 ",
              "USER root"
            ]
       in ruleCatchesNot "DL3002" $ Text.unlines dockerFile

    it "ingore pragma with comment" $
      let dockerFile =
            [ "FROM ubuntu",
              "# hadolint ignore=DL3002 # foobar",
              "USER root"
            ]
       in ruleCatchesNot "DL3002" $ Text.unlines dockerFile

    it "shell pragma with comment" $
      let dockerFile =
            [ "# hadolint shell=powershell # foobar",
              "FROM ubuntu"
            ]
       in ruleCatchesNot "DL1001" $ Text.unlines dockerFile
