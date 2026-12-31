module Hadolint.StageNamesSpec (spec) where

import Data.Default
import Data.Text qualified as Text
import Hadolint (Configuration (..))
import Helpers
import Test.Hspec

spec :: SpecWith ()
spec = do
  let ?config = def
  describe "Stage names - Docker ignores their case" $ do
    it "DL3006: base image is a stage" $
      ruleCatchesNot "DL3006" $
        Text.unlines ["FROM debian:12 AS build", "FROM Build"]
    it "DL3022: copy from a stage" $
      ruleCatchesNot "DL3022" $
        Text.unlines ["FROM debian:12 AS Build", "FROM debian:12", "COPY --from=build /a /b"]
    it "DL3022: copy from a stage in upper case" $
      ruleCatchesNot "DL3022" $
        Text.unlines ["FROM debian:12 AS build", "FROM debian:12", "COPY --from=BUILD /a /b"]
    it "DL3022: copy from an unknown stage" $
      ruleCatches "DL3022" $
        Text.unlines ["FROM debian:12 AS Build", "FROM debian:12", "COPY --from=other /a /b"]
    it "DL3023: copy from the same stage" $
      ruleCatches "DL3023" $
        Text.unlines ["FROM debian:12 AS Build", "COPY --from=build /a /b"]
    it "DL3024: duplicate stage name" $
      ruleCatches "DL3024" $
        Text.unlines ["FROM debian:12 AS Build", "FROM debian:12 AS build"]
    it "DL3045: WORKDIR of the parent stage" $
      ruleCatchesNot "DL3045" $
        Text.unlines ["FROM debian:12 AS Base", "WORKDIR /app", "FROM base", "COPY a b"]
    it "DL4006: SHELL of the parent stage" $
      ruleCatchesNot "DL4006" $
        Text.unlines
          [ "FROM debian:12 AS Base",
            "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
            "FROM base",
            "RUN foo | bar"
          ]
  describe "Stage names - trusted registries" $ do
    let ?config = def {allowedRegistries = ["trusted.com"]}
    it "DL3026: base image is a stage" $
      ruleCatchesNot "DL3026" $
        Text.unlines ["FROM trusted.com/debian:12 AS Base", "FROM base"]
    it "DL3026: copy from a stage" $
      ruleCatchesNot "DL3026" $
        Text.unlines ["FROM trusted.com/debian:12 AS Base", "FROM trusted.com/debian:12", "COPY --from=base /a /b"]
    it "DL3026: mount from a stage" $
      ruleCatchesNot "DL3026" $
        Text.unlines ["FROM trusted.com/debian:12 AS Base", "FROM trusted.com/debian:12", "RUN --mount=type=bind,from=base,target=/x ls /x"]
    it "DL3026: an untrusted image" $
      ruleCatches "DL3026" $
        Text.unlines ["FROM trusted.com/debian:12 AS Base", "FROM trusted.com/debian:12", "COPY --from=other /a /b"]
