module Hadolint.VariablesSpec (spec) where

import Data.Default
import Data.List (mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Hadolint (Configuration (..), LabelType (..))
import Hadolint.Variables
import Helpers
import Language.Docker.Parser (parseText)
import Language.Docker.Syntax
import Test.Hspec

-- | The instructions of a Dockerfile, with their variables expanded.
evaluated :: [Text] -> [Instruction Text]
evaluated ls =
  case parseText (Text.unlines ls) of
    Left err -> error (show err)
    Right file -> map (instruction . snd) (snd (mapAccumL step initial file))

-- | The value of the last @USER@.
user :: [Text] -> Text
user ls = last ("" : [u | User u <- evaluated ls])

spec :: SpecWith ()
spec = do
  describe "Variables - expansion" $ do
    let vars =
          Map.fromList
            [ ("X", Known "x"),
              ("EMPTY", Known ""),
              ("UNSET", Unset),
              ("PATHS", Known "/a/b/a.tar.gz"),
              ("PARTLY", Known "1-$OTHER")
            ]
        expands txt result =
          it (Text.unpack txt <> " -> " <> Text.unpack result) $
            expand '\\' vars txt `shouldBe` result
        keeps txt = expands txt txt

    "$X" `expands` "x"
    "${X}" `expands` "x"
    "a${X}b$X/c" `expands` "axbx/c"
    "\"$X\"" `expands` "\"x\""
    "\"it's $X\"" `expands` "\"it's x\""
    "$EMPTY" `expands` ""
    "$PARTLY" `expands` "1-$OTHER"

    describe "keeps what is not known" $ do
      keeps "$OTHER"
      keeps "${OTHER}"
      keeps "$UNSET"
      keeps "$XY"
      keeps "${OTHER:-x}"
      keeps "${OTHER#x}"
      keeps "${PARTLY:-x}"
      keeps "${PARTLY#1}"
      keeps "${X"
      keeps "${X:0:1}"
      keeps "$"

    describe "keeps what Docker does not expand" $ do
      keeps "'$X'"
      keeps "\\$X"
      keeps "$$X"
      keeps "$1X"

    describe "default values" $ do
      "${X:-y}" `expands` "x"
      "${EMPTY:-y}" `expands` "y"
      "${EMPTY-y}" `expands` ""
      "${UNSET:-y}" `expands` "y"
      "${UNSET-y}" `expands` "y"
      "${UNSET:-\"y\"}" `expands` "y"
      "${UNSET:-${X}z}" `expands` "xz"
      "${EMPTY:+a\\}b}c" `expands` "c"
      "${X:+y}" `expands` "y"
      "${EMPTY:+y}" `expands` ""
      "${EMPTY+y}" `expands` "y"
      "${UNSET+y}" `expands` ""
      "${X:?message}" `expands` "x"
      "${X?message}" `expands` "x"
      keeps "${UNSET:?message}"

    describe "patterns" $ do
      "${PATHS#*/}" `expands` "a/b/a.tar.gz"
      "${PATHS##*/}" `expands` "a.tar.gz"
      "${PATHS%.*}" `expands` "/a/b/a.tar"
      "${PATHS%%.*}" `expands` "/a/b/a"
      "${PATHS#b}" `expands` "/a/b/a.tar.gz"
      "${PATHS%z}" `expands` "/a/b/a.tar.g"
      "${PATHS#/?}" `expands` "/b/a.tar.gz"
      "${PATHS/a/$X}" `expands` "/x/b/a.tar.gz"
      "${PATHS//a/$X}" `expands` "/x/b/x.txr.gz"
      "${PATHS//a}" `expands` "//b/.tr.gz"
      keeps "${PATHS#[/]}"
      keeps "${PATHS/#a/b}"

    it "uses the given escape character" $
      expand '`' vars "`$X \\$X" `shouldBe` "`$X \\x"

  describe "Variables - scope" $ do
    it "does not see a global ARG in a stage" $
      user ["ARG A=1", "FROM scratch", "USER $A"] `shouldBe` "$A"

    it "sees a global ARG that the stage declares" $
      user ["ARG A=1", "FROM scratch", "ARG A", "USER $A"] `shouldBe` "1"

    it "uses the default of the stage instead of the global one" $
      user ["ARG A=1", "FROM scratch", "ARG A=2", "USER $A"] `shouldBe` "2"

    it "does not see an ARG before it is declared" $
      user ["FROM scratch", "USER $A", "ARG A=1"] `shouldBe` "$A"

    it "keeps the default when an ARG is declared again without one" $
      user ["FROM scratch", "ARG A=1", "ARG A", "USER $A"] `shouldBe` "1"

    it "uses the last ARG or ENV" $ do
      user ["FROM scratch", "ENV A=1", "ARG A=2", "USER $A"] `shouldBe` "2"
      user ["FROM scratch", "ARG A=1", "ENV A=2", "USER $A"] `shouldBe` "2"

    it "keeps an ENV when a later ARG has no default" $ do
      user ["FROM scratch", "ENV A=1", "ARG A", "USER $A"] `shouldBe` "1"
      user ["ARG A", "FROM scratch", "ENV A=1", "ARG A", "USER $A"] `shouldBe` "1"

    it "replaces an ENV with the global ARG that the stage declares" $
      user ["ARG A=2", "FROM scratch", "ENV A=1", "ARG A", "USER $A"] `shouldBe` "2"

    it "drops the spaces after an ENV without an equals sign" $
      user ["FROM scratch", "ENV A 1 ", "USER $A"] `shouldBe` "1"

    it "expands the values of ARG and ENV" $
      user ["FROM scratch", "ARG A=1", "ARG B=${A}2", "ENV C=${B}3", "USER $C"] `shouldBe` "123"

    it "uses one value for a variable throughout an ENV" $
      user ["FROM scratch", "ENV A=1", "ENV A=2 B=$A", "USER $B"] `shouldBe` "1"

    it "starts a stage without the variables of the previous one" $
      user ["FROM scratch", "ENV A=1", "FROM scratch", "USER $A"] `shouldBe` "$A"

    it "inherits the variables of a parent stage" $
      user ["FROM scratch AS Base", "ENV A=1", "ARG B=2", "FROM scratch", "FROM base", "USER $A:$B"]
        `shouldBe` "1:2"

    it "finds a parent stage that a variable names" $
      user ["ARG P=base", "FROM scratch AS base", "ENV A=1", "FROM $P", "USER $A"] `shouldBe` "1"

    it "does not know the values that the builder sets" $
      user ["ARG TARGETARCH", "FROM scratch", "ARG TARGETARCH", "USER ${TARGETARCH:-x}"]
        `shouldBe` "${TARGETARCH:-x}"

    it "does not expand a default in single quotes" $
      user ["FROM scratch", "ARG A=1", "ARG B='$A'", "USER $B"] `shouldBe` "$A"

    it "does not expand an ENV in single quotes" $
      user ["FROM scratch", "ARG A=1", "ENV B='$A'", "USER $B"] `shouldBe` "\\$A"

    it "empties a variable with an empty default" $
      user ["FROM scratch", "ARG A=1", "ARG A=", "USER a${A:-b}"] `shouldBe` "ab"

    it "stops expanding when the values grow too long" $
      let file = "FROM scratch" : "ARG A=xx" : replicate 60 "ARG A=$A$A" <> ["USER $A"]
       in Text.length (user file) `shouldSatisfy` (< 10000)

    it "does not replace into a text that is too long" $
      let long = Text.replicate 4000 "a"
       in user ["FROM scratch", "ARG A=" <> long, "USER ${A//a/$A}"] `shouldBe` "${A//a/$A}"

    it "respects the escape directive" $
      user ["# escape=`", "FROM scratch", "ARG A=1", "USER \\$A`$A"] `shouldBe` "\\1`$A"

  describe "Variables - instructions" $ do
    it "splits an image into its parts" $
      [ (image, tag, digest, alias)
      | From BaseImage {..} <- evaluated ["ARG I=example.com/a/b:1@sha256:abc", "FROM $I AS c"]
      ]
        `shouldBe` [(Image (Just "example.com") "a/b", Just "1", Just "sha256:abc", Just "c")]

    it "expands several ports in one variable" $
      [ps | Expose (Ports ps) <- evaluated ["FROM scratch", "ARG P=\"80 53/udp\"", "ARG E=99", "EXPOSE $P 90-$E $Q"]]
        `shouldBe` [ [ PortSpec (Port 80 TCP),
                       PortSpec (Port 53 UDP),
                       PortRangeSpec (PortRange (Port 90 TCP) (Port 99 TCP)),
                       PortSpec (PortStr "$Q")
                     ]
                   ]

    it "keeps a reference if nothing is left of the text" $ do
      user ["FROM scratch", "ARG A=\"\"", "USER $A"] `shouldBe` "$A"
      user ["FROM scratch", "ARG A=\"\"", "USER a$A"] `shouldBe` "a"

    it "does not change ENV, ARG and ONBUILD" $
      let file = ["FROM scratch", "ARG A=1", "ARG B=$A", "ENV C=$A", "ONBUILD USER $A"]
       in Right (evaluated file) `shouldBe` either (Left . show) (Right . map instruction) (parseText (Text.unlines file))

  describe "Variables - rules" $ do
    let ?config = def

    it "DL3006: untagged image in an ARG" $
      ruleCatches "DL3006" "ARG I=debian\nFROM $I"
    it "DL3006: tagged image in an ARG" $
      ruleCatchesNot "DL3006" "ARG I=debian:12\nFROM $I"
    it "DL3006: unknown image" $
      ruleCatchesNot "DL3006" "ARG I\nFROM $I"
    it "DL3007: latest in an ARG" $
      ruleCatches "DL3007" "ARG V=latest\nFROM debian:$V"
    it "DL3007: latest as the default of a reference" $
      ruleCatches "DL3007" "ARG V\nFROM debian:${V:-latest}"
    it "DL3011: port in an ARG" $
      ruleCatches "DL3011" "FROM scratch\nARG P=70000\nEXPOSE $P"
    it "DL3019: cache mount in an ARG" $
      ruleCatchesNot "DL3019" "FROM alpine:3\nARG C=/var/cache/apk\nRUN --mount=type=cache,target=$C apk add foo=1"
    it "DL3056: version in a label" $
      let ?config = def {labelSchema = Map.singleton "v" SemVer}
       in do
            ruleCatchesNot "DL3056" "FROM scratch\nARG V=1.2.3\nLABEL v=$V"
            ruleCatches "DL3056" "FROM scratch\nARG V=1.2.3\nLABEL v='$V'"
    it "DL3020: URL in an ARG" $
      ruleCatchesNot "DL3020" "FROM scratch\nARG U=https://example.com/a\nADD $U /a"
    it "DL3020: file in an ARG" $
      ruleCatches "DL3020" "FROM scratch\nARG U=a.txt\nADD $U /a"

    describe "DL3026: registry in an ARG" $ do
      let ?config = def {allowedRegistries = ["example.com"]}
      it "trusted" $ ruleCatchesNot "DL3026" "ARG R=example.com\nFROM $R/a:1"
      it "not trusted" $ ruleCatches "DL3026" "ARG R=example.org\nFROM $R/a:1"

  describe "Variables - RUN" $ do
    let ?config = def
    let apk ls = "FROM alpine:3\nARG P=\"foo=1 bar=2\"\nARG Q=\"foo=1 bar\"\n" <> Text.unlines ls

    it "splits the words in a variable" $
      assertChecks (apk ["RUN apk add --no-cache $P"]) (failsWith 0 "DL3018")
    it "checks each of them" $
      ruleCatches "DL3018" $
        apk ["RUN apk add --no-cache $Q"]
    it "does not split a quoted variable" $
      assertChecks (apk ["RUN apk add --no-cache \"$Q\""]) (failsWith 0 "DL3018")
    it "joins the words with the text around them" $
      ruleCatches "DL3018" $
        apk ["RUN apk add --no-cache $P-r0 baz$Q"]
    it "does not expand in single quotes" $
      ruleCatches "DL3018" $
        apk ["RUN apk add --no-cache '$P'"]
    it "does not expand without a shell" $
      ruleCatches "DL3018" $
        apk ["RUN [\"apk\", \"add\", \"--no-cache\", \"$P\"]"]
    it "does not use a variable that the script assigns" $
      ruleCatches "DL3018" $
        apk ["RUN P=foo && apk add --no-cache $P"]
    it "does not use a variable that an expansion assigns" $ do
      ruleCatches "DL3018" $ apk ["RUN : \"${P:=foo}\"; apk add --no-cache $P"]
      ruleCatches "DL3018" $ apk ["RUN : ${P=foo}; apk add --no-cache $P"]
    it "does not use a variable that the script loops over" $
      ruleCatches "DL3018" $
        apk ["RUN for P in a b; do apk add --no-cache $P; done"]
    it "does not use a variable that the script reads" $
      ruleCatches "DL3018" $
        apk ["RUN read -r P < file; apk add --no-cache $P"]
    it "does not use variables when the script may set any" $
      ruleCatches "DL3018" $
        apk ["RUN . ./file; apk add --no-cache $P"]
    it "expands in a heredoc" $
      assertChecks (apk ["RUN <<EOF", "apk add --no-cache $P", "EOF"]) (failsWith 0 "DL3018")
    it "gives ShellCheck the original script" $
      ruleCatches "SC2016" "FROM scratch\nARG A=1\nRUN echo '$A'"
    it "finds a command in a variable" $
      ruleCatches "DL3004" "FROM scratch\nARG CMD=sudo\nRUN $CMD id"
    it "finds a command and its arguments in a variable" $
      ruleCatches "DL3018" "FROM alpine:3\nARG CMD=\"apk add --no-cache\"\nRUN $CMD foo"
    it "finds a command after an empty variable" $
      ruleCatches "DL3018" "FROM alpine:3\nARG SUDO=\"\"\nRUN $SUDO apk add --no-cache foo"
    it "does not expand in single quotes within a default" $
      ruleCatches "DL3018" "FROM alpine:3\nARG P\nARG Q=foo=1\nRUN apk add --no-cache ${P:-'$Q'}"
    it "does not expand an escaped dollar within a default" $
      ruleCatches "DL3018" "FROM alpine:3\nARG P\nARG Q=foo=1\nRUN apk add --no-cache ${P:-\\$Q}"
    it "does not split a quoted default" $
      ruleCatchesNot "DL3018" "FROM alpine:3\nARG P\nRUN apk add --no-cache ${P:-\"foo=1 bar\"}"
    it "splits a value that is used instead of a quoted default" $
      ruleCatches "DL3018" "FROM alpine:3\nARG P=\"foo=1 bar\"\nRUN apk add --no-cache ${P:-\"baz=1\"}"
    it "splits a default" $
      ruleCatches "DL3018" "FROM alpine:3\nARG P\nRUN apk add --no-cache ${P:-foo=1 bar}"
    it "finds flags in a variable" $
      ruleCatchesNot "DL3018" "FROM alpine:3\nARG F=\"--no-cache --virtual .deps\"\nRUN apk add $F foo=1"
