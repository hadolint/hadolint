module Hadolint.ProcessSpec (spec) where

import Data.List (nub, sort)
import Hadolint.Process (formatRuleList, ruleInfos)
import Hadolint.Rule (RuleInfo (..), formatRuleInfo, unRuleCode)
import Test.Hspec
import qualified Data.Text as Text

spec :: SpecWith ()
spec = do
  describe "ruleInfos" $ do
    it "lists every DL rule once, sorted by code" $ do
      let codes = map (unRuleCode . ruleCode) ruleInfos
      codes `shouldBe` sort codes
      codes `shouldBe` nub codes
      length codes `shouldBe` 73
      head codes `shouldBe` "DL1001"
      last codes `shouldBe` "DL4006"

    it "gives every rule a message" $ do
      map ruleMessage ruleInfos `shouldSatisfy` all (not . Text.null)

    it "formats one rule per line" $ do
      formatRuleInfo (head ruleInfos)
        `shouldBe` "DL1001: Please refrain from using inline ignore pragmas `# hadolint ignore=DLxxxx`."
      length (Text.lines formatRuleList) `shouldBe` length ruleInfos
