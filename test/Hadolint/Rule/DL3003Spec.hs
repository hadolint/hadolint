module Hadolint.Rule.DL3003Spec (spec) where

import Data.Default
import Helpers
import Test.Hspec


spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3003 - Use WORKDIR to switch to a directory." $ do
    it "ok using WORKDIR" $ ruleCatchesNot "DL3003" "WORKDIR /opt"
    it "not ok using cd" $ ruleCatches "DL3003" "RUN cd /opt"
    it "ok using cd in a subshell" $ ruleCatchesNot "DL3003" "RUN (cd /opt && make)"
    it "ok using cd in a nested subshell" $ ruleCatchesNot "DL3003" "RUN ( (cd /opt && make) )"
    it "ok building in a subshell and cleaning up" $
      ruleCatchesNot "DL3003" "RUN git clone https://example.com/jo.git /tmp/jo && (cd /tmp/jo && make) && rm -rf /tmp/jo"
    it "not ok using cd after a subshell" $ ruleCatches "DL3003" "RUN (cd /opt && make) && cd /tmp"
    it "not ok using cd in a brace group" $ ruleCatches "DL3003" "RUN { cd /opt; make; }"
