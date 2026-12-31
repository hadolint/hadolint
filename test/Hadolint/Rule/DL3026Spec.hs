module Hadolint.Rule.DL3026Spec (spec) where

import Data.Default
import Data.Foldable (toList)
import Data.Text as Text
import Hadolint (Configuration (..))
import Hadolint.Rule (CheckFailure (..))
import Helpers
import Test.Hspec

spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3026 - Use only an allowed registry in the FROM image" $ do
    it "does not warn on empty allowed registries" $ do
      let dockerFile =
            [ "FROM random.com/debian"
            ]
      ruleCatchesNot "DL3026" $ Text.unlines dockerFile

    it "warn on non-allowed registry" $ do
      let dockerFile =
            [ "FROM random.com/debian"
            ]
      let ?config = def {allowedRegistries = ["docker.io"]}

      ruleCatches "DL3026" $ Text.unlines dockerFile

    it "does not warn on allowed registries" $ do
      let dockerFile =
            [ "FROM random.com/debian"
            ]
      let ?config = def {allowedRegistries = ["x.com", "random.com"]}

      ruleCatchesNot "DL3026" $ Text.unlines dockerFile

    it "doesn't warn on scratch image" $ do
      let dockerFile =
            [ "FROM scratch"
            ]
      let ?config = def {allowedRegistries = ["x.com", "random.com"]}

      ruleCatchesNot "DL3026" $ Text.unlines dockerFile

    it "allows all forms of docker.io" $ do
      let dockerFile =
            [ "FROM ubuntu:18.04 AS builder1",
              "FROM zemanlx/ubuntu:18.04 AS builder2",
              "FROM docker.io/zemanlx/ubuntu:18.04 AS builder3"
            ]
      let ?config = def {allowedRegistries = ["docker.io"]}

      ruleCatchesNot "DL3026" $ Text.unlines dockerFile

    it "allows using previous stages" $ do
      let dockerFile =
            [ "FROM random.com/foo AS builder1",
              "FROM builder1 AS builder2"
            ]
      let ?config = def {allowedRegistries = ["random.com"]}

      ruleCatchesNot "DL3026" $ Text.unlines dockerFile

    it "warn on non-allowed wildcard registry" $ do
      let dockerFile =
            [ "FROM x.com/debian"
            ]
      let ?config = def {allowedRegistries = ["*.random.com"]}

      ruleCatches "DL3026" $ Text.unlines dockerFile

    it "does not warn on allowed wildcard registries" $ do
      let dockerFile =
            [ "FROM foo.random.com/debian"
            ]
      let ?config = def {allowedRegistries = ["x.com", "*.random.com"]}

      ruleCatchesNot "DL3026" $ Text.unlines dockerFile

    it "does not warn on * registry" $ do
      let dockerFile =
            [ "FROM ubuntu:18.04 AS builder1",
              "FROM zemanlx/ubuntu:18.04 AS builder2",
              "FROM docker.io/zemanlx/ubuntu:18.04 AS builder3"
            ]
      let ?config = def {allowedRegistries = ["*"]}

      ruleCatchesNot "DL3026" $ Text.unlines dockerFile

    it "does warn on copy from untrusted registry" $ do
      let dockerfile =
            Text.unlines
              ["COPY --from=untrusted.com/repo/image:tag /foo /bar"]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in ruleCatches "DL3026" dockerfile

    it "does not warn on copy from untrusted registry" $ do
      let dockerfile =
            Text.unlines
              ["COPY --from=trusted.com/repo/image:tag /foo /bar"]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in ruleCatchesNot "DL3026" dockerfile

    it "does not warn on copy from a stage by its number" $ do
      let dockerfile =
            Text.unlines
              [ "FROM trusted.com/repo/image:tag",
                "FROM trusted.com/repo/image:tag",
                "COPY --from=0 /foo /bar"
              ]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in ruleCatchesNot "DL3026" dockerfile

    it "warn on run with bind mount from untrusted registry" $ do
      let dockerfile =
            Text.unlines
              ["RUN --mount=type=bind,from=untrusted.com/repo/image:tag,target=/foo foobar"]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in ruleCatches "DL3026" dockerfile

    it "warn on run with cache mount from untrusted registry" $ do
      let dockerfile =
            Text.unlines
              ["RUN --mount=type=cache,from=untrusted.com/repo/image:tag,target=/foo foobar"]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in ruleCatches "DL3026" dockerfile

    it "don't warn on run with bind mount from trusted registry" $ do
      let dockerfile =
            Text.unlines
              ["RUN --mount=type=bind,from=trusted.com/repo/image:tag,target=/foo foobar"]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in ruleCatchesNot "DL3026" dockerfile

    it "don't warn on run with cache mount from trusted registry" $ do
      let dockerfile =
            Text.unlines
              ["RUN --mount=type=cache,from=trusted.com/repo/image:tag,target=/foo foobar"]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in ruleCatchesNot "DL3026" dockerfile

    it "distrust all forms of docker.io if trusted registries are given" $ do
      let dockerFile =
            [ "FROM ubuntu:18.04 AS builder1",
              "FROM zemanlx/ubuntu:18.04 AS builder2",
              "FROM docker.io/zemanlx/ubuntu:18.04 AS builder3"
            ]
      let ?config = def {allowedRegistries = ["trusted.com"]}
       in assertChecks (Text.unlines dockerFile) (failsWith 3 "DL3026")

    it "trusts only the images below the path of a registry" $ do
      let ?config = def {allowedRegistries = ["gcr.io/distroless"]}
      ruleCatchesNot "DL3026" "FROM gcr.io/distroless/base-debian10:latest"
      ruleCatchesNot "DL3026" "COPY --from=gcr.io/distroless/base-debian10 /foo /bar"
      ruleCatches "DL3026" "FROM gcr.io/other/base-debian10"
      ruleCatches "DL3026" "FROM gcr.io/distroless-fake/base-debian10"
      ruleCatches "DL3026" "FROM example.com/distroless/base-debian10"
      ruleCatches "DL3026" "FROM distroless/base-debian10"

    it "trusts registry paths with several components, a slash or a wildcard" $ do
      let ?config = def {allowedRegistries = ["gcr.io/a/b/", "*.example.com/team", "quay.io/org-*"]}
      ruleCatchesNot "DL3026" "FROM gcr.io/a/b/image"
      ruleCatches "DL3026" "FROM gcr.io/a/image"
      ruleCatchesNot "DL3026" "FROM eu.example.com/team/image"
      ruleCatches "DL3026" "FROM eu.example.com/image"
      ruleCatchesNot "DL3026" "FROM quay.io/org-one/image"
      ruleCatches "DL3026" "FROM quay.io/one/image"

    it "trusts paths on docker.io" $ do
      let ?config = def {allowedRegistries = ["docker.io/library", "docker.io/zemanlx"]}
      ruleCatchesNot "DL3026" "FROM ubuntu:18.04"
      ruleCatchesNot "DL3026" "FROM docker.io/ubuntu:18.04"
      ruleCatchesNot "DL3026" "FROM zemanlx/ubuntu:18.04"
      ruleCatches "DL3026" "FROM someone/ubuntu:18.04"

    it "still trusts all images of a registry without a path" $ do
      let ?config = def {allowedRegistries = ["gcr.io"]}
      ruleCatchesNot "DL3026" "FROM gcr.io/distroless/base-debian10:latest"

    it "names the allowed registry in the error message" $ do
      let dockerFile =
            [ "FROM random.com/debian"
            ]
      let ?config = def {allowedRegistries = ["magic-repo.domain.com"]}
      assertChecks (Text.unlines dockerFile) $ \checks ->
        [message failure | failure <- toList checks, code failure == "DL3026"]
          `shouldBe` ["Use only an allowed registry (magic-repo.domain.com) in the FROM image"]

    it "names multiple allowed registries in the error message" $ do
      let dockerFile =
            [ "FROM random.com/debian"
            ]
      let ?config = def {allowedRegistries = ["trusted.com", "docker.io"]}
      assertChecks (Text.unlines dockerFile) $ \checks ->
        [message failure | failure <- toList checks, code failure == "DL3026"]
          `shouldBe` ["Use only an allowed registry (docker.io, trusted.com) in the FROM image"]
