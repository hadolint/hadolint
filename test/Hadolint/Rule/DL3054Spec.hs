module Hadolint.Rule.DL3054Spec (spec) where

import Data.Default
import Hadolint (Configuration (..))
import qualified Data.Map as Map
import qualified Hadolint.Rule as Rule
import Helpers
import Test.Hspec


spec :: SpecWith ()
spec = do
  let ?config = def { labelSchema = Map.fromList [("spdxlabel", Rule.Spdx)] }

  describe "DL3054 - Label `<label>` is not a valid SPDX license identifier." $ do
    it "not ok with label not containing SPDX identifier" $ do
      ruleCatches "DL3054" "LABEL spdxlabel=\"not-spdx\""
      onBuildRuleCatches "DL3054" "LABEL spdxlabel=\"not-spdx\""
    it "ok with label containing SPDX identifier" $ do
      ruleCatchesNot "DL3054" "LABEL spdxlabel=\"BSD-3-Clause\""
      onBuildRuleCatchesNot "DL3054" "LABEL spdxlabel=\"MIT\""
    it "ok with other label not containing SPDX identifier" $ do
      ruleCatchesNot "DL3054" "LABEL other=\"fooo\""
      onBuildRuleCatchesNot "DL3054" "LABEL other=\"bar\""
    it "ok with label containing a composite SPDX license expression" $ do
      ruleCatchesNot "DL3054" "LABEL spdxlabel=\"Apache-2.0 OR MIT\""
      ruleCatchesNot "DL3054" "LABEL spdxlabel=\"(MIT AND BSD-3-Clause) OR Apache-2.0\""
      onBuildRuleCatchesNot "DL3054" "LABEL spdxlabel=\"Apache-2.0 OR MIT\""
    it "ok with label containing an SPDX license with an exception" $ do
      ruleCatchesNot "DL3054" "LABEL spdxlabel=\"GPL-2.0-only WITH Classpath-exception-2.0\""
    it "ok with label containing an SPDX license or any later version" $ do
      ruleCatchesNot "DL3054" "LABEL spdxlabel=\"Apache-2.0+\""
    it "ok with label containing a custom SPDX license reference" $ do
      ruleCatchesNot "DL3054" "LABEL spdxlabel=\"LicenseRef-Proprietary\""
    it "not ok with unknown license in an SPDX license expression" $ do
      ruleCatches "DL3054" "LABEL spdxlabel=\"MIT OR not-spdx\""
      onBuildRuleCatches "DL3054" "LABEL spdxlabel=\"MIT OR not-spdx\""
    it "not ok with unknown exception in an SPDX license expression" $ do
      ruleCatches "DL3054" "LABEL spdxlabel=\"MIT WITH not-spdx\""
    it "not ok with incomplete SPDX license expression" $ do
      ruleCatches "DL3054" "LABEL spdxlabel=\"MIT OR\""
      ruleCatches "DL3054" "LABEL spdxlabel=\"(MIT\""
    it "not ok with SPDX licenses that are not joined by an operator" $ do
      ruleCatches "DL3054" "LABEL spdxlabel=\"MIT Apache-2.0\""
      ruleCatches "DL3054" "LABEL spdxlabel=\"MIT, Apache-2.0\""
