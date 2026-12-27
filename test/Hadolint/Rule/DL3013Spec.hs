module Hadolint.Rule.DL3013Spec (spec) where

import Data.Default
import Data.Text (Text)
import Helpers
import Test.Hspec


spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL3013 - Pin versions in pip." $ do
    it "pip2 version not pinned" $ do
      ruleCatches "DL3013" "RUN pip2 install MySQL_python"
      onBuildRuleCatches "DL3013" "RUN pip2 install MySQL_python"
    it "pip3 version not pinned" $ do
      ruleCatches "DL3013" "RUN pip3 install MySQL_python"
      onBuildRuleCatches "DL3013" "RUN pip2 install MySQL_python"
    it "pip3 version pinned" $ do
      ruleCatchesNot "DL3013" "RUN pip3 install MySQL_python==1.2.2"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install MySQL_python==1.2.2"
    it "pip3 install from local package" $ do
      ruleCatchesNot "DL3013" "RUN pip3 install mypkg.whl"
      ruleCatchesNot "DL3013" "RUN pip3 install mypkg.tar.gz"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install mypkg.whl"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install mypkg.tar.gz"
    it "pip install requirements" $ do
      ruleCatchesNot "DL3013" "RUN pip install -r requirements.txt"
      onBuildRuleCatchesNot "DL3013" "RUN pip install -r requirements.txt"
    it "pip install requirements with long flag" $ do
      ruleCatchesNot "DL3013" "RUN pip install --requirement requirements.txt"
      onBuildRuleCatchesNot "DL3013" "RUN pip install --requirement requirements.txt"
    it "pip install use setup.py" $ do
      ruleCatchesNot "DL3013" "RUN pip install ."
      onBuildRuleCatchesNot "DL3013" "RUN pip install ."
    it "pip version not pinned" $ do
      ruleCatches "DL3013" "RUN pip install MySQL_python"
      onBuildRuleCatches "DL3013" "RUN pip install MySQL_python"
    it "pip version pinned" $ do
      ruleCatchesNot "DL3013" "RUN pip install MySQL_python==1.2.2"
      onBuildRuleCatchesNot "DL3013" "RUN pip install MySQL_python==1.2.2"
    it "pip version pinned with ~= operator" $ do
      ruleCatchesNot "DL3013" "RUN pip install MySQL_python~=1.2.2"
      onBuildRuleCatchesNot "DL3013" "RUN pip install MySQL_python~=1.2.2"
    it "pip version pinned with === operator" $ do
      ruleCatchesNot "DL3013" "RUN pip install MySQL_python===1.2.2"
      onBuildRuleCatchesNot "DL3013" "RUN pip install MySQL_python===1.2.2"
    it "pip version pinned with flag --ignore-installed" $ do
      ruleCatchesNot "DL3013" "RUN pip install --ignore-installed MySQL_python==1.2.2"
      onBuildRuleCatchesNot "DL3013" "RUN pip install --ignore-installed MySQL_python==1.2.2"
    it "pip version pinned with flag --build" $ do
      ruleCatchesNot "DL3013" "RUN pip3 install --build /opt/yamllint yamllint==1.20.0"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install --build /opt/yamllint yamllint==1.20.0"
    it "pip version pinned with flag --prefix" $ do
      ruleCatchesNot "DL3013" "RUN pip3 install --prefix /opt/yamllint yamllint==1.20.0"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install --prefix /opt/yamllint yamllint==1.20.0"
    it "pip version pinned with flag --root" $ do
      ruleCatchesNot "DL3013" "RUN pip3 install --root /opt/yamllint yamllint==1.20.0"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install --root /opt/yamllint yamllint==1.20.0"
    it "pip version pinned with flag --target" $ do
      ruleCatchesNot "DL3013" "RUN pip3 install --target /opt/yamllint yamllint==1.20.0"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install --target /opt/yamllint yamllint==1.20.0"
    it "pip version pinned with flag --trusted-host" $ do
      ruleCatchesNot "DL3013" "RUN pip3 install --trusted-host host example==1.2.2"
      onBuildRuleCatchesNot "DL3013" "RUN pip3 install --trusted-host host example==1.2.2"
    it "pip version not pinned after an attached flag value" $ do
      ruleCatches "DL3013" "RUN pip install -t/opt requests"
      onBuildRuleCatches "DL3013" "RUN pip install -t/opt requests"
    it "pip version pinned with python -m" $ do
      ruleCatchesNot "DL3013" "RUN python -m pip install example==1.2.2"
      onBuildRuleCatchesNot "DL3013" "RUN python -m pip install example==1.2.2"
    it "pip version not pinned with python -m" $ do
      ruleCatches "DL3013" "RUN python -m pip install example"
      onBuildRuleCatches "DL3013" "RUN python -m pip install --index-url url example"
    it "pip install git" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install git+https://github.com/rtfd/r-ext.git@0.6-alpha#egg=r-ext"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install git+https://github.com/rtfd/r-ext.git@0.6-alpha#egg=r-ext"
      ruleCatchesNot
        "DL3013"
        "RUN pip install git+ssh://github.com/rtfd/r-ext.git@0.6-alpha#egg=r-ext"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install git+ssh://github.com/rtfd/r-ext.git@0.6-alpha#egg=r-ext"
    it "pip install unversioned git" $ do
      ruleCatches
        "DL3013"
        "RUN pip install git+https://github.com/rtfd/read-ext.git#egg=read-ext"
      onBuildRuleCatches
        "DL3013"
        "RUN pip install git+https://github.com/rtfd/read-ext.git#egg=read-ext"
      ruleCatches
        "DL3013"
        "RUN pip install git+ssh://github.com/rtfd/read-ext.git#egg=read-ext"
      onBuildRuleCatches
        "DL3013"
        "RUN pip install git+ssh://github.com/rtfd/read-ext.git#egg=read-ext"
    it "pip install local dir" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install foo/bar"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install foo/bar"
    it "pip install https url package" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install https://foo.bar/baz.zip"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install https://foo.bar/baz.zip"
    it "pip install upper bound" $ do
      ruleCatchesNot "DL3013" "RUN pip install 'alabaster>=0.7'"
      onBuildRuleCatchesNot "DL3013" "RUN pip install 'alabaster>=0.7'"
    it "pip install lower bound" $ do
      ruleCatchesNot "DL3013" "RUN pip install 'alabaster<0.7'"
      onBuildRuleCatchesNot "DL3013" "RUN pip install 'alabaster<0.7'"
    it "pip install excluded version" $ do
      ruleCatchesNot "DL3013" "RUN pip install 'alabaster!=0.7'"
      onBuildRuleCatchesNot "DL3013" "RUN pip install 'alabaster!=0.7'"
    it "pip install user directory" $ do
      ruleCatchesNot "DL3013" "RUN pip install MySQL_python==1.2.2 --user"
      onBuildRuleCatchesNot "DL3013" "RUN pip install MySQL_python==1.2.2 --user"
    it "pip install no pip version check" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install MySQL_python==1.2.2 --disable-pip-version-check"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install MySQL_python==1.2.2 --disable-pip-version-check"
    it "pip install --index-url" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://eg.com/foo foobar==1.0.0"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://eg.com/foo foobar==1.0.0"
    it "pip install index-url with -i flag" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://eg.com/foo foobar==1.0.0"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://eg.com/foo foobar==1.0.0"
    it "pip install --index-url with --extra-index-url" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://eg.com/foo --extra-index-url https://ex-eg.io/foo foobar==1.0.0"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://eg.com/foo --extra-index-url https://ex-eg.io/foo foobar==1.0.0"
    it "pip install no cache dir" $ do
      ruleCatchesNot "DL3013" "RUN pip install MySQL_python==1.2.2 --no-cache-dir"
      onBuildRuleCatchesNot "DL3013" "RUN pip install MySQL_python==1.2.2 --no-cache-dir"
    it "pip install constraints file - long version argument" $ do
      ruleCatchesNot "DL3013" "RUN pip install pykafka --constraint http://foo.bar.baz"
      onBuildRuleCatchesNot "DL3013" "RUN pip install pykafka --constraint http://foo.bar.baz"
    it "pip install constraints file - short version argument" $ do
      ruleCatchesNot "DL3013" "RUN pip install pykafka -c http://foo.bar.baz"
      onBuildRuleCatchesNot "DL3013" "RUN pip install pykafka -c http://foo.bar.baz"
    it "pip install --index-url with --extra-index-url with basic auth" $ do
      ruleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://user:pass@eg.com/foo --extra-index-url https://user:pass@ex-eg.io/foo foobar==1.0.0"
      onBuildRuleCatchesNot
        "DL3013"
        "RUN pip install --index-url https://user:pass@eg.com/foo --extra-index-url https://user:pass@ex-eg.io/foo foobar==1.0.0"
    it "pipenv is not pip" $ do
      ruleCatchesNot "DL3013" "RUN pipenv install black"
      onBuildRuleCatchesNot "DL3013" "RUN pipenv install black"
    it "pipx version not pinned" $ do
      ruleCatches "DL3013" "RUN pipx install black"
      onBuildRuleCatches "DL3013" "RUN pipx install black"
    it "pipx install --python argument is not a package" $ do
      ruleCatchesNot "DL3013" "RUN pipx install --python \"$(which python)\" \"poetry==1.8.5\""
      onBuildRuleCatchesNot "DL3013" "RUN pipx install --python \"$(which python)\" \"poetry==1.8.5\""
    it "pip install --root-user-action argument is not a package" $ do
      ruleCatchesNot "DL3013" "RUN pip install --no-cache-dir --root-user-action ignore poetry==1.8.5"
      onBuildRuleCatchesNot "DL3013" "RUN pip install --no-cache-dir --root-user-action ignore poetry==1.8.5"
    it "pip install flag=value still checks the package" $ do
      ruleCatches "DL3013" "RUN pip install --root-user-action=ignore mypkg"
      onBuildRuleCatches "DL3013" "RUN pip install --root-user-action=ignore mypkg"
    it "pip version pinned with flags that take a value" $ do
      let pinned flag = "RUN pip install " <> flag <> " requests==2.32.3"
          flags :: [Text]
          flags =
            [ "--timeout 60",
              "--retries 5",
              "--cert ca.pem",
              "--client-cert client.pem",
              "--cache-dir .cache",
              "--log pip.log",
              "--report report.json",
              "--exists-action i",
              "--config-settings editable_mode=compat",
              "-C editable_mode=compat"
            ]
      mapM_ (ruleCatchesNot "DL3013" . pinned) flags
      mapM_ (onBuildRuleCatchesNot "DL3013" . pinned) flags
    it "pip version not pinned with flags that take a value" $ do
      ruleCatches "DL3013" "RUN pip install --timeout 60 requests"
      onBuildRuleCatches "DL3013" "RUN pip install --timeout 60 requests"
    it "pip install dependency group" $ do
      ruleCatchesNot "DL3013" "RUN pip install --group dev"
      onBuildRuleCatchesNot "DL3013" "RUN pip install --group dev"
    it "pip install local project with extras" $ do
      ruleCatchesNot "DL3013" "RUN pip install \".[dev]\""
      ruleCatchesNot "DL3013" "RUN pip install '..[dev,test]' requests==2.32.3"
      onBuildRuleCatchesNot "DL3013" "RUN pip install \".[dev]\""
    it "pip version not pinned next to local project with extras" $ do
      ruleCatches "DL3013" "RUN pip install \".[dev]\" requests"
      onBuildRuleCatches "DL3013" "RUN pip install \".[dev]\" requests"
